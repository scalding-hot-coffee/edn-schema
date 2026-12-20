(ns com.shc.edn-schema.graph-test
  (:require [clojure.test :refer [deftest is]]
            [com.shc.edn-schema.core :as schema]))

(deftest arbitrary-data
  (doseq [data [42 nil false :key [] {} '() #{}
                {:items [nil 0 -3 false [1 1] [] {}] :empty nil}
                {:list '(1 2) :set #{:one :two} :map {"s" 42 1 "one"}}
                {:db/id 42 :schema/index 0 :repeated [1 1]}
                [{:x 42} {:x "mixed"} {:x [42]} {:x {:y 5}}]
                {[:a :b] "complex key"}]]
    (let [{:keys [schema tx-data]} (schema/prepare data)]
      (is (every? #(and (= :db/add (first %)) (neg? (second %))) tx-data))
      (is (= data (schema/read-tree schema (map rest tx-data) -1))))))

(deftest schema-inference
  (let [{:keys [schema]} (schema/prepare [{:n 1 :pair [1 2] :label "x"}
                                          {:n 2 :label :mixed}])]
    (is (= :db.type/long (get-in schema [:n :db/valueType])))
    (is (nil? (:label schema)))
    (is (= {:db/valueType :db.type/ref :db/cardinality :db.cardinality/many}
           (:pair schema)))))

(deftest opt-in-references
  (let [data {:children [{:parent '()} {:parent '()}]
              :alias '(:children 0)
              :values [1 2 nil]
              :shared '(:values)}
        {:keys [schema datoms]} (schema/prepare data {:datom vector :reference? list?})
        loaded (schema/read-tree schema (reverse datoms) 1)]
    (is (= data loaded))
    (is (list? (get-in loaded [:children 0 :parent])))
    (let [alias (some (fn [[_ a v]] (when (= :alias a) v)) datoms)]
      (is (contains? (set datoms) [alias :parent 1]))
      (is (contains? (set datoms) [alias :schema/index 0]))))
  (is (thrown? clojure.lang.ExceptionInfo
               (schema/prepare {:link '(:missing)} {:reference? list?}))))
