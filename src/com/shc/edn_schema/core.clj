(ns com.shc.edn-schema.core
  "Pure EDN to schema and transaction data. No database dependency."
  (:require [com.shc.edn-schema.graph :as graph]))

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
        ;; data (e.g., data uses the same key with different types in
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

(defn- process-vector
  "Process a vector value under a key. Each element is handled by its
   own type — scalars get :schema/index + :schema/value, maps become child
   entities, nested vectors decompose recursively. Heterogeneous vectors
   are supported."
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
    (do (check-type! ctx key (graph/type-of-value value))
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

(defn- prepare-objects
  "Walk EDN data and return {:schema ... :entities ...} ready for any
   Datalog store. Pure — no database dependency.

   walker-output: {:objects {identity-map data-map}}
   identity-keys: keywords forming entity identity

   Heterogeneous data (same key, different types; mixed vectors) is
   legitimate and handled: types widen to schemaless, vectors decompose
   per-element."
  [{:keys [objects]} identity-keys]
  ;; Normalize: non-map data (scalars) wrapped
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

(defn prepare
  "Prepare arbitrary EDN as {:schema ... :tx-data ...}. Options:
   :datom constructs bulk facts from three arguments, returning :datoms.
   :reference? identifies collections representing paths to shared nodes.
   :identity-key opts into unique keyword identities, including :db/ident.
   :reference-attributes names a set of direct keyword or keyword-set links.
   A sequence of identity keys retains the original object-map API."
  ([data] (graph/prepare data {}))
  ([data options]
   (if (map? options)
     (graph/prepare data options)
     (prepare-objects data options))))

(defn prepare-identities
  "Prepare identity assertions and cumulative schema. Carry only :inference
   from the previous batch. Commit every identity batch before any content."
  ([data options] (prepare-identities data options nil))
  ([data options inference] (graph/prepare-identities data options inference)))

(defn prepare-content
  "Prepare transaction data against already asserted identities using lookup
   refs. Supply the final :inference when importing multiple batches."
  ([data options] (prepare-content data options nil))
  ([data options inference] (graph/prepare data options true inference)))

(defn read-tree
  "Read a graph from triples and the entity id of its root."
  [schema triples root]
  (graph/read-tree schema triples root))
