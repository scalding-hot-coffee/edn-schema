(ns com.shc.edn-schema.graph
  "EDN graph conversion. Storage and connections belong to the caller.")

(defn type-of-value
  "The Datalevin type keyword for a scalar value, or nil."
  [value]
  (cond
    (nil? value) nil
    (int? value) :db.type/long
    (float? value) :db.type/double
    (string? value) :db.type/string
    (boolean? value) :db.type/boolean
    (keyword? value) :db.type/keyword
    (symbol? value) :db.type/symbol
    :else :schemaless))

;; These attributes describe the shape of an edge. A key can hold
;; a vector, a reference or a scalar on different entities.
(def ^:private markers #{:schema/vector :schema/reference :schema/nil})

(def ^:private structure
  (assoc (zipmap markers (repeat {:db/valueType :db.type/keyword
                                  :db/cardinality :db.cardinality/many}))
         :schema/items {:db/valueType :db.type/ref
                        :db/cardinality :db.cardinality/many}))

(defn- attribute? [k]
  (and (keyword? k) (not (#{"db" "schema"} (namespace k)))))

(defn- attribute-map? [x identity-key]
  (and (map? x)
       (every? #(or (attribute? %) (and identity-key (= % identity-key))) (keys x))))

(defn- inspect-tree [tree reference? identity-key reference-attributes prior names]
  ;; Keep one inferred type per attribute. Reference wins over scalar,
  ;; since a scalar can be boxed on a mixed attribute.
  (let [types (java.util.HashMap. ^java.util.Map (:types prior {}))
        many (java.util.HashSet. ^java.util.Collection (:many prior #{}))
        targets (java.util.HashMap.)
        shapes (java.util.HashMap. ^java.util.Map (:shapes prior {}))]
    (letfn [(scan [v]
              (cond
                (reference? v)
                (let [target (get-in tree v)]
                  (when-not (or (map? target) (vector? target))
                    (throw (ex-info "Dangling reference" {:path v})))
                  (.putIfAbsent targets (vec v) (inc (.size targets))))
                (attribute-map? v identity-key)
                (do
                  (when (and names (contains? v identity-key))
                    (let [id (get v identity-key)]
                      (when-not (and (keyword? id) (.add ^java.util.Set names id))
                        (throw (ex-info "Invalid or duplicate identity" {:key id})))))
                  (doseq [[k x] v :when (some? x)]
                    (if (contains? reference-attributes k)
                      (let [shape (cond (keyword? x) :one
                                        (and (set? x) (every? keyword? x)) :many
                                        :else (throw (ex-info "Expected a keyword or set of keywords"
                                                              {:attribute k :value x})))
                            previous (.put shapes k shape)]
                        (when (and previous (not= shape previous))
                          (throw (ex-info "Inconsistent reference cardinality" {:attribute k})))
                        (.put types k :db.type/ref)
                        (when (= :many shape) (.add many k)))
                      (let [t (if (coll? x) :db.type/ref (type-of-value x))
                            prev (.get types k)]
                        (.put types k (cond (or (= prev :db.type/ref) (= t :db.type/ref)) :db.type/ref
                                            (and prev (not= prev t)) :schemaless
                                            :else t))
                        (when (vector? x) (.add many k))
                        (when (coll? x) (scan x))))))
                (and identity-key (map? v) (some #{identity-key} (keys v)))
                (throw (ex-info "Identity map contains reserved or non-keyword fields"
                                {:key (get v identity-key)}))
                (coll? v) (run! scan v)))]
      (.put targets [] 1)
      (scan tree)
      {:targets targets
       :inference (when names {:types (into {} types) :many (set many) :shapes (into {} shapes)})
       :schema (into (assoc structure :schema/index {:db/valueType :db.type/long})
                     (for [[a t] types :when (not= t :schemaless)]
                       [a (cond-> {:db/valueType t}
                            (.contains many a) (assoc :db/cardinality :db.cardinality/many)
                            (= a identity-key) (assoc :db/unique :db.unique/value))]))})))

(defn- ref-attrs [schema]
  (into #{} (keep (fn [[a s]] (when (= :db.type/ref (:db/valueType s)) a))) schema))

(defn- check-options [{:keys [identity-key reference-attributes datom]
                       :or {reference-attributes #{}}} split?]
  (when (and split? (or datom (nil? identity-key)))
    (throw (ex-info "Two-pass preparation requires an identity key and transaction mode" {})))
  (when-not (and (set? reference-attributes)
                 (or (and (nil? identity-key) (empty? reference-attributes))
                     (and (or (= :db/ident identity-key) (attribute? identity-key))
                          (not (contains? reference-attributes identity-key))
                          (every? attribute? reference-attributes))))
    (throw (ex-info "Invalid identity or reference attributes" {:identity-key identity-key
                                                                :reference-attributes reference-attributes}))))

(defn prepare-identities [tree {:keys [reference? identity-key reference-attributes]
                                :or {reference? (constantly false) reference-attributes #{}}
                                :as options} prior]
  (check-options options true)
  (let [names (java.util.LinkedHashSet.)
        {:keys [schema inference]} (inspect-tree tree reference? identity-key reference-attributes prior names)]
    {:schema (assoc schema :schema/identity {:db/valueType :db.type/keyword}
                           :schema/lookup (:schema/reference structure))
     :inference inference
     :tx-data (mapv (fn [i key] [:db/add (- i) identity-key key]) (iterate inc 1) names)}))

(defn prepare
  "Use negative tempids for transactions, positive ids for fresh bulk loads."
  [tree {:keys [reference? datom identity-key reference-attributes]
         :or {reference? (constantly false) reference-attributes #{}} :as options}
   & [content? prior]]
  (check-options options content?)
  (let [{:keys [^java.util.HashMap targets schema]}
        (inspect-tree tree reference? identity-key reference-attributes prior nil)
        schema (cond-> schema
                 identity-key (assoc :schema/identity {:db/valueType :db.type/keyword}
                                     :schema/lookup (:schema/reference structure)))
        identities (java.util.HashMap.)
        named (java.util.HashMap.)
        pending (java.util.ArrayList.)
        refs (ref-attrs schema)
        facts (java.util.ArrayList.)
        next-id (volatile! (.size targets))]
    (letfn [(emit! [e a v]
              (.add facts (if datom
                            (datom e a v)
                            [:db/add (- e) a (if (refs a) (- v) v)])))
            (id [path] (or (.get targets path) (vswap! next-id inc)))
            (fields [e node path]
              (when (or (= 1 e) (empty? node)) (emit! e :schema/type :map))
              (when (and identity-key (contains? node identity-key))
                (let [key (get node identity-key)]
                  (when-not (keyword? key)
                    (throw (ex-info "Identity must be a keyword" {:key key :path path})))
                  (when content? (.put named (- e) [identity-key key]))
                  (when (.put identities key e)
                    (throw (ex-info "Duplicate identity" {:key key :path path})))))
              (doseq [[a v] node]
                (cond (nil? v) (emit! e :schema/nil a)
                      (contains? reference-attributes a)
                      (do (emit! e :schema/lookup a)
                          (doseq [key (if (set? v) v [v])]
                            (.add pending [e a key])))
                      (refs a) (link e a v (conj path a))
                      :else (emit! e a v))))
            (items [e a xs path]
              (emit! e :schema/vector a)
              (doseq [[idx x] (map-indexed vector xs)]
                (let [p (conj path idx)
                      child (id p)]
                  (emit! e a child)
                  (emit! child :schema/index idx)
                  (node child x p))))
            (node [e x path]
              (cond (reference? x) (link e :schema/items x path)
                    (attribute-map? x identity-key) (fields e x path)
                    (vector? x) (items e :schema/items x path)
                    (coll? x)
                    (do (emit! e :schema/type (cond (map? x) :entries (set? x) :set :else :list))
                        (items e :schema/items (if (map? x) (mapv vec x) x) path))
                    (nil? x) (emit! e :schema/nil :schema/value)
                    :else (emit! e :schema/value x)))
            (link [e a v path]
              (cond
                (reference? v) (do (emit! e :schema/reference a)
                                   (emit! e a (.get targets (vec v))))
                (and (vector? v) (not (.containsKey targets path))) (items e a v path)
                :else
                (let [child (id path)]
                  (emit! e a child)
                  (node child v path))))]
      (when identity-key (emit! 1 :schema/identity identity-key))
      (node 1 tree [])
      ;; Resolve after containment so forward links and cycles share the original entity.
      (doseq [[e a key] pending]
        (if content?
          (.add facts [:db/add (- e) a [identity-key key]])
          (if-let [target (.get identities key)]
            (emit! e a target)
            (throw (ex-info "Unknown identity" {:attribute a :key key})))))
      {:schema schema
       (if datom :datoms :tx-data)
       (if content?
         ;; Resolve named subjects and containment edges as well as declared
         ;; links. Anonymous children keep their transaction-local tempids.
         (into [] (for [[op e a v] facts :when (not= a identity-key)]
                    [op (get named e e) a (if (refs a) (get named v v) v)]))
         (vec facts))})))

(defn read-tree
  "Reconstruct EDN from a schema, [entity attribute value] triples and root id."
  [schema triples root]
  (let [ref? (ref-attrs schema)
        rows (java.util.HashMap.)
        links (java.util.ArrayList.)
        paths (java.util.HashMap.)]
    ;; One index scan avoids a database lookup for every token.
    (doseq [[e a v] triples]
      (let [row (.get rows e)]
        (.put rows e (cond
                       (or (markers a) (= :schema/lookup a)) (update row a (fnil conj #{}) v)
                       (ref? a) (update row a (fnil conj []) v)
                       :else (assoc row a v)))))
    (letfn [(field [row a path]
              (let [v (get row a)]
                (cond
                  (contains? (:schema/lookup row) a)
                  (let [identity-key (:schema/identity (.get rows root))
                        values (map #(or (get (.get rows %) identity-key)
                                         (throw (ex-info "Missing identity target" {:attribute a :id %}))) v)]
                    (if (= :db.cardinality/many (get-in schema [a :db/cardinality]))
                      (set values)
                      (or (first values) (throw (ex-info "Missing identity edge" {:attribute a})))))
                  (contains? (:schema/reference row) a)
                  (do (.add links [path (first v)]) nil)
                  (contains? (:schema/vector row) a)
                  (mapv #(node %2 (conj path %1)) (range)
                        (sort-by #(:schema/index (.get rows %)) v))
                  (ref? a) (node (first v) path)
                  :else v)))
            (node [e path]
              (when (.put paths e path)
                (throw (ex-info "Repeated containment edge" {:entity e})))
              (let [row (.get rows e)]
                (when-not row
                  (throw (ex-info "Missing child entity" {:entity e})))
                (cond
                  (contains? row :schema/value) (:schema/value row)
                  (contains? (:schema/nil row) :schema/value) nil
                  (or (contains? row :schema/items)
                      (contains? (:schema/vector row) :schema/items))
                  (let [xs (field row :schema/items path)]
                    (case (:schema/type row)
                      :list (apply list xs)
                      :set (set xs)
                      :entries (into {} xs)
                      xs))
                  :else
                  (reduce (fn [m a] (assoc m a (field row a (conj path a))))
                          (zipmap (:schema/nil row) (repeat nil))
                          (into (into (:schema/vector row #{}) (:schema/lookup row))
                                (remove #(= "schema" (namespace %))) (keys row))))))]
      (reduce (fn [tree [path target]]
                (if-let [dest (.get paths target)]
                  (assoc-in tree path (apply list dest))
                  (throw (ex-info "Missing reference target" {:path path :target target}))))
              (node root []) links))))
