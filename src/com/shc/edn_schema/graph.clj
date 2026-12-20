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

(defn- attribute-map? [x]
  (and (map? x)
       (every? #(and (keyword? %) (not (#{"db" "schema"} (namespace %)))) (keys x))))

(defn- inspect-tree [tree reference?]
  ;; Keep one inferred type per attribute. Reference wins over scalar,
  ;; since a scalar can be boxed on a mixed attribute.
  (let [types (java.util.HashMap.)
        many (java.util.HashSet.)
        targets (java.util.HashMap.)]
    (letfn [(scan [v]
              (cond
                (reference? v)
                (let [target (get-in tree v)]
                  (when-not (or (map? target) (vector? target))
                    (throw (ex-info "Dangling reference" {:path v})))
                  (.putIfAbsent targets (vec v) (inc (.size targets))))
                (attribute-map? v)
                (doseq [[k x] v :when (some? x)]
                  (let [t (if (coll? x) :db.type/ref (type-of-value x))
                        prev (.get types k)]
                    (.put types k (cond (or (= prev :db.type/ref) (= t :db.type/ref)) :db.type/ref
                                        (and prev (not= prev t)) :schemaless
                                        :else t))
                    (when (vector? x) (.add many k))
                    (when (coll? x) (scan x))))
                (coll? v) (run! scan v)))]
      (.put targets [] 1)
      (scan tree)
      {:targets targets
       :schema (into (assoc structure :schema/index {:db/valueType :db.type/long})
                     (for [[a t] types :when (not= t :schemaless)]
                       [a (cond-> {:db/valueType t}
                            (.contains many a) (assoc :db/cardinality :db.cardinality/many))]))})))

(defn- ref-attrs [schema]
  (into #{} (keep (fn [[a s]] (when (= :db.type/ref (:db/valueType s)) a))) schema))

(defn prepare
  "Use negative tempids for transactions, positive ids for fresh bulk loads."
  [tree {:keys [reference? datom] :or {reference? (constantly false)}}]
  (let [{:keys [^java.util.HashMap targets schema]} (inspect-tree tree reference?)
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
              (doseq [[a v] node]
                (cond (nil? v) (emit! e :schema/nil a)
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
                    (attribute-map? x) (fields e x path)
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
      (node 1 tree [])
      {:schema schema (if datom :datoms :tx-data) (vec facts)})))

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
                       (markers a) (update row a (fnil conj #{}) v)
                       (ref? a) (update row a (fnil conj []) v)
                       :else (assoc row a v)))))
    (letfn [(field [row a path]
              (let [v (get row a)]
                (cond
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
                          (into (:schema/vector row #{})
                                (remove #(= "schema" (namespace %))) (keys row))))))]
      (reduce (fn [tree [path target]]
                (if-let [dest (.get paths target)]
                  (assoc-in tree path (apply list dest))
                  (throw (ex-info "Missing reference target" {:path path :target target}))))
              (node root []) links))))
