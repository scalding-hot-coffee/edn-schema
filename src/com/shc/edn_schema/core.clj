(ns com.shc.edn-schema.core
  "Store namespaced EDN in Datalevin with minimal invented structure.

   The ONLY invented attribute is :schema/index, added to children of
   ordered ref vectors to preserve array position. Everything else uses
   names already present in the source data.

   Each entity gets a Datalevin tempid. Identity-map values become tempid
   refs, resolved by Datalevin within a single transaction."
  (:require [clojure.walk :as walk]))

(defn identity-map?
  "True when a value is a map containing all identity keys."
  [value identity-keys]
  (and (map? value)
       (every? #(contains? value %) identity-keys)))

(defn prepare-entities
  "Take the COS walker's output {:objects {...}} and produce Datalevin
   transaction data. Each entity gets a :db/id tempid. Identity-map
   values become tempid refs. Ref vector targets get :schema/index."
  [{:keys [objects]} identity-keys]
  (let [tempid-map (into {}
                         (map-indexed (fn [i identity] [identity (- (inc i))]))
                         (keys objects))
        index-attrs (atom {})]
    (doseq [[_identity data] objects
            [_key value] data
            :when (and (vector? value) (seq value)
                       (every? #(identity-map? % identity-keys) value))]
      (doseq [[idx ref] (map-indexed vector value)]
        (swap! index-attrs
               (fn [m]
                 (if (contains? m ref) m (assoc m ref idx))))))
    (mapv (fn [[identity data]]
            (let [tempid (get tempid-map identity)
                  ;; Merge identity keys INTO the entity data
                  prepared (merge {:db/id tempid} identity
                                  (into {}
                                        (map (fn [[k v]]
                                               [k (cond
                                                    (identity-map? v identity-keys)
                                                    (get tempid-map v)
                                                    (and (vector? v) (seq v)
                                                         (every? #(identity-map? % identity-keys) v))
                                                    (mapv #(get tempid-map %) v)
                                                    :else v)]))
                                        data))]
              (if-let [idx (get @index-attrs identity)]
                (assoc prepared :schema/index idx)
                prepared)))
          objects)))

(defn infer-schema
  "Infer Datalevin schema from prepared entities.
   Only identity keys, refs, and :schema/index get explicit entries."
  [entities identity-keys]
  (let [schema (atom {})]
    (doseq [entity entities
            [key value] entity]
      (cond
        (= key :db/id) nil
        (contains? (set identity-keys) key)
        (swap! schema assoc key
               {:db/unique :db.unique/identity
                :db/valueType :db.type/long
                :db/cardinality :db.cardinality/one})
        (= key :schema/index)
        (swap! schema assoc key
               {:db/valueType :db.type/long
                :db/cardinality :db.cardinality/one})
        (and (integer? value) (neg? value))
        (swap! schema assoc key
               {:db/valueType :db.type/ref
                :db/cardinality :db.cardinality/one})
        (and (vector? value) (seq value)
             (every? #(and (integer? %) (neg? %)) value))
        (swap! schema assoc key
               {:db/valueType :db.type/ref
                :db/cardinality :db.cardinality/many})))
    @schema))
