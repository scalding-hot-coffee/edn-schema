(ns com.shc.edn-schema.core
  "Infer a Datalevin-compatible schema and transaction data from arbitrary
   namespaced EDN. Pure — no database dependency.

   Two invented attributes:
   - :schema/index — position of a child in any ordered collection
   - :schema/value — the scalar value when a vector element is a leaf

   Everything else uses names already present in the source data.
   The original key is the recursive link for nested structures.

   Rules:
   - Same key with different scalar types → throw
   - Heterogeneous vector (mixed element types) → throw
   - :schema/value is always schemaless (generic leaf wrapper)
   - :schema/index is always :db.type/long
   - Vectors of identity maps → cardinality-many refs + :schema/index on targets
   - Vectors of scalars → child entities with :schema/index + :schema/value
   - Vectors of vectors → recursive decomposition, original key as link
   - Nested maps without identity → child entities linked by the original key"
  (:require [clojure.set :as set]))

;;; Predicates ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn identity-map?
  "True when a value is a map containing all identity keys."
  [value identity-keys]
  (and (map? value)
       (every? #(contains? value %) identity-keys)))

(defn scalar?
  "True for non-collection, non-nil EDN leaf values."
  [value]
  (and (not (coll? value))
       (not (nil? value))))

(defn- type-of-value
  "The Datalevin type keyword for a scalar value, or nil."
  [value]
  (cond
    (nil? value) nil
    (integer? value) :db.type/long
    (float? value) :db.type/double
    (string? value) :db.type/string
    (boolean? value) :db.type/boolean
    (keyword? value) :db.type/keyword
    (symbol? value) :db.type/symbol
    :else :schemaless))

(defn- check-scalar-types
  "All elements must have the same scalar type. Throw if not."
  [elements key]
  (let [types (distinct (map type-of-value elements))
        concrete (remove nil? types)]
    (when (and (> (count concrete) 1)
               (not (some #{:schemaless} concrete))
               (not= (count (distinct concrete)) 1))
      (throw (ex-info "Heterogeneous vector: elements have different types"
                      {:key key
                       :types concrete})))))

;;; Context ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defrecord Ctx
  [identity-keys
   tempid-counter
   entities
   tempid-map
   key-types])

(defn- new-ctx [identity-keys]
  (->Ctx identity-keys (atom 0) (atom []) (atom {}) (atom {})))

(defn- next-tempid! [ctx]
  (swap! (:tempid-counter ctx) dec))

(defn- add-entity! [ctx entity]
  (swap! (:entities ctx) conj entity)
  entity)

(defn- check-type!
  "Record the type of a key's value. Throw on conflict.
   :schema/value is exempt (always schemaless)."
  [ctx key value-type]
  (when (and (keyword? key)
             (not= key :schema/value)
             (not (contains? (set (:identity-keys ctx)) key)))
    (let [existing (get @(:key-types ctx) key)]
      (if (and existing
               (not= existing value-type)
               (not= existing :schemaless)
               (not= value-type :schemaless))
        ;; Cross-entity type differences are legitimate in heterogeneous
        ;; data (e.g., PDF uses the same key with different types in
        ;; different dictionary types). Widen to schemaless.
        (swap! (:key-types ctx) assoc key :schemaless)
        (swap! (:key-types ctx) assoc key (or existing value-type))))))

;;; Value processing ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(declare process-value)

(defn- resolve-tempid
  "Get or create a tempid for an identity map."
  [ctx identity-map]
  (or (get @(:tempid-map ctx) identity-map)
      (let [tid (next-tempid! ctx)]
        (swap! (:tempid-map ctx) assoc identity-map tid)
        tid)))

(defn- process-scalar-vector
  "Decompose a vector of scalars into child entities.
   Each child gets :schema/index and :schema/value.
   Returns a vector of tempids for the parent."
  [ctx key elements]
  (check-type! ctx key :db.type/ref)
  (check-scalar-types elements key)
  (mapv (fn [idx scalar]
          (let [tid (next-tempid! ctx)]
            (add-entity! ctx {:db/id tid
                              :schema/index idx
                              :schema/value scalar})
            tid))
        (range) elements))

(defn- process-ref-vector
  "Process a vector of identity maps. Add :schema/index to targets.
   Returns vector of tempids."
  [ctx key elements]
  (check-type! ctx key :db.type/ref)
  (mapv #(resolve-tempid ctx %) elements))

(defn- process-map-vector
  "Process a vector of non-identity maps. Each becomes a child entity
   with :schema/index added. Returns vector of tempids."
  [ctx key elements]
  (check-type! ctx key :db.type/ref)
  (mapv (fn [idx m]
          (let [tid (next-tempid! ctx)
                processed (into {}
                                 (map (fn [[k v]]
                                        [k (process-value ctx k v)]))
                                 m)]
            (add-entity! ctx (merge {:db/id tid :schema/index idx}
                                     processed))
            tid))
        (range) elements))

(defn- process-vector-of-vectors
  "Recursively decompose a vector of vectors. Original key is the link."
  [ctx key elements]
  (check-type! ctx key :db.type/ref)
  (let [id-keys (:identity-keys ctx)]
    (mapv (fn [idx inner-vec]
            (let [tid (next-tempid! ctx)
                  inner-type (cond
                               (every? #(and (map? %) (identity-map? % id-keys)) inner-vec) :identity-map
                               (every? map? inner-vec) :map
                               (every? vector? inner-vec) :vector
                               (every? #(or (scalar? %) (nil? %)) inner-vec) :scalar
                               :else :heterogeneous)]
              (case inner-type
                :scalar (let [refs (process-scalar-vector ctx key inner-vec)]
                          (add-entity! ctx {:db/id tid
                                            :schema/index idx
                                            key refs}))
                :identity-map (let [refs (process-ref-vector ctx key inner-vec)]
                                (add-entity! ctx {:db/id tid
                                                  :schema/index idx
                                                  key refs}))
                :vector (let [refs (process-vector-of-vectors ctx key inner-vec)]
                          (add-entity! ctx {:db/id tid
                                            :schema/index idx
                                            key refs}))
                :map (let [refs (process-map-vector ctx key inner-vec)]
                       (add-entity! ctx {:db/id tid
                                         :schema/index idx
                                         key refs}))
                :heterogeneous (throw (ex-info "Heterogeneous vector"
                                               {:key key :elements elements}))
                nil (add-entity! ctx {:db/id tid :schema/index idx :key []}))
              tid))
          (range) elements)))

(defn- process-vector
  "Process a vector value under a key. Each element is handled by its
   own type — scalars get :schema/index + :schema/value, maps become child
   entities, nested vectors decompose recursively. Heterogeneous vectors
   are legitimate in PDF (name trees, CID width arrays)."
  [ctx key value]
  (if (empty? value)
    value
    (let [id-keys (:identity-keys ctx)]
      (mapv (fn [idx el]
              (cond
                ;; Identity map → add index to the target entity
                (and (map? el) (identity-map? el id-keys))
                (do (check-type! ctx key :db.type/ref)
                    (resolve-tempid ctx el))
                ;; Scalar → child entity with index + value
                ;; (nil elements get index only; absent :schema/value = nil)
                (or (scalar? el) (nil? el))
                (let [tid (next-tempid! ctx)
                      entity (cond-> {:db/id tid :schema/index idx}
                               (some? el) (assoc :schema/value el))]
                  (add-entity! ctx entity)
                  (do (check-type! ctx key :db.type/ref)
                      tid))
                ;; Nested vector → child entity with recursive decomposition
                (vector? el)
                (let [tid (next-tempid! ctx)
                      refs (process-vector ctx key el)]
                  (add-entity! ctx {:db/id tid
                                    :schema/index idx
                                    key refs})
                  (check-type! ctx key :db.type/ref)
                  tid)
                ;; Non-identity map → child entity with index
                (map? el)
                (let [tid (next-tempid! ctx)
                      processed (into {}
                                      (map (fn [[k v]]
                                             [k (process-value ctx k v)]))
                                      el)]
                  (add-entity! ctx (merge {:db/id tid
                                            :schema/index idx}
                                           processed))
                  (check-type! ctx key :db.type/ref)
                  tid)
                :else el))
              (range) value))))

(defn- process-nested-map
  "Process a non-identity map value. Creates a child entity.
   Returns the tempid."
  [ctx key value]
  (check-type! ctx key :db.type/ref)
  (let [tid (next-tempid! ctx)
        processed (into {}
                        (map (fn [[k v]]
                               [k (process-value ctx k v)]))
                        value)]
    (add-entity! ctx (merge {:db/id tid} processed))
    tid))

(defn- process-value
  "Process a single value under a key. Returns the Datalevin-ready value
   (scalar, tempid, or vector of tempids). May create child entities."
  [ctx key value]
  (cond
    (nil? value) nil
    (identity-map? value (:identity-keys ctx))
    (do (check-type! ctx key :db.type/ref)
        (resolve-tempid ctx value))
    (vector? value)
    (process-vector ctx key value)
    (map? value)
    (process-nested-map ctx key value)
    :else
    (do (check-type! ctx key (type-of-value value))
        value)))

;;; Entity processing ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- process-entity
  "Process one top-level entity. Children created during value processing
   are placed after the parent, so top-level entities come first."
  [ctx identity data index]
  (let [tempid (resolve-tempid ctx identity)
        merged (merge identity data)
        before-count (count @(:entities ctx))
        processed (into {}
                        (map (fn [[k v]]
                               [k (process-value ctx k v)]))
                        merged)
        entity (cond-> processed
                 (some? index) (assoc :schema/index index)
                 true (assoc :db/id tempid))
        all-entities @(:entities ctx)
        previous (vec (take before-count all-entities))
        children (vec (drop before-count all-entities))]
    (reset! (:entities ctx)
            (into previous (cons entity children)))))

;;; Schema inference ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn- infer-ref-cardinality
  "Check if a key's values include any vectors (→ cardinality-many)."
  [entities key]
  (let [values (keep #(get % key) entities)]
    (if (some vector? values)
      :db.cardinality/many
      :db.cardinality/one)))

(defn infer-schema
  "Walk entities and produce a Datalevin schema map."
  [entities identity-keys key-types]
  (let [attrs (into #{} (mapcat keys) entities)
        classify (fn [attr]
                   (cond
                     (contains? (set identity-keys) attr)
                     [attr {:db/unique :db.unique/identity
                            :db/valueType :db.type/long
                            :db/cardinality :db.cardinality/one}]

                     (= attr :schema/index)
                     [attr {:db/valueType :db.type/long
                            :db/cardinality :db.cardinality/one}]

                     (= attr :schema/value)
                     nil

                     (= :db.type/ref (get key-types attr))
                     [attr {:db/valueType :db.type/ref
                            :db/cardinality (infer-ref-cardinality entities attr)}]

                     :else
                     (let [t (get key-types attr)]
                       (when (and t (not= t :schemaless))
                         [attr {:db/valueType t
                                :db/cardinality :db.cardinality/one}]))))]
    (into {} (keep classify attrs))))

;;; Main entry point ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defn prepare
  "Walk EDN data and return {:schema ... :entities ...} ready for any
   Datalog store. Pure — no database dependency.

   walker-output: {:objects {identity-map data-map}}
   identity-keys: keywords forming entity identity

   Throws on:
   - Same key with different scalar types
   - Heterogeneous vectors (mixed element types)"
  [{:keys [objects]} identity-keys]
  ;; Normalize: non-map data (COS scalars like names/numbers) wrapped
  ;; as {:schema/value data} so the walker sees a map
  (let [objects (into {}
                      (map (fn [[identity data]]
                             [identity (if (map? data)
                                        data
                                        {:schema/value data})]))
                      objects)
        ctx (new-ctx identity-keys)
        index-map (atom {})]
    (doseq [[_identity data] objects
            [_key value] data
            :when (and (vector? value)
                       (seq value)
                       (every? #(and (map? %) (identity-map? % identity-keys)) value))]
      (doseq [[idx ref] (map-indexed vector value)]
        (swap! index-map
               (fn [m]
                 (if (contains? m ref) m (assoc m ref idx))))))
    (doseq [[identity data] objects]
      (process-entity ctx identity data (get @index-map identity)))
    {:schema (infer-schema @(:entities ctx)
                           identity-keys
                           @(:key-types ctx))
     :entities @(:entities ctx)}))
