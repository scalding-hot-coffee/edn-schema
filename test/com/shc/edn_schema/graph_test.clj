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

(deftest identity-links
  (let [tree [{:db/ident :item/a :next :item/b :options #{:item/a :item/b}
               :label :item/b :ordered [:item/b :item/b]}
              {:db/ident :item/b :next :item/a :options #{}}
              {:next nil :levels (sorted-map 1 "first" 2 "last")}]
        options {:identity-key :db/ident :reference-attributes #{:next :options}}
        {:keys [schema tx-data]} (schema/prepare tree options)
        triples (map rest tx-data)
        named (into {} (for [[e a v] triples :when (= a :db/ident)] [v e]))]
    (is (nil? (:db/ident (:schema (schema/prepare tree)))))
    (is (= :db.unique/value (get-in schema [:db/ident :db/unique])))
    (is (= :db.type/ref (get-in schema [:next :db/valueType])))
    (is (= :db.cardinality/many (get-in schema [:options :db/cardinality])))
    (is (= 2 (count named)))
    (is (contains? (set triples) [(named :item/a) :next (named :item/b)]))
    (is (contains? (set triples) [(named :item/a) :label :item/b]))
    (is (= tree (schema/read-tree schema (reverse triples) -1)))
    (let [{:keys [schema datoms]} (schema/prepare tree (assoc options :datom vector))]
      (is (= tree (schema/read-tree schema (reverse datoms) 1))))
    (doseq [bad [[{:db/ident :a} {:db/ident :a}]
                 {:db/ident "a"} {:db/ident nil} {:db/ident :a :db/id 5} {:next :missing}
                 {:options #{:missing}} {:options [:a :a]} {:next false}
                 [{:db/ident :a :next :a} {:next #{:a}}]]]
      (is (thrown? clojure.lang.ExceptionInfo (schema/prepare bad options))))
    (is (thrown? clojure.lang.ExceptionInfo (schema/prepare tree (dissoc options :identity-key))))
    (is (thrown? clojure.lang.ExceptionInfo (schema/prepare tree {:identity-key :db/id}))))
  (let [tree {:id :root :link :nested :child {:id :nested :back '()}}
        {:keys [schema datoms]} (schema/prepare tree {:identity-key :id
                                                      :reference-attributes #{:link}
                                                      :reference? list? :datom vector})]
    (is (= tree (schema/read-tree schema datoms 1)))))

(deftest split-graph-transactions
  (let [opts {:identity-key :id :reference-attributes #{:next :friends}}
        a [{:id :a :next :b :name "A" :mixed 9 :friends #{:a :b}}]
        b [{:id :b :next :a :name "B" :mixed [3 4]}]
        first-pass (schema/prepare-identities a opts)
        second-pass (schema/prepare-identities b opts (:inference first-pass))
        {:keys [schema tx-data]} (schema/prepare-content a opts (:inference second-pass))
        facts (set tx-data)]
    (is (= [[:db/add -1 :id :a]] (:tx-data first-pass)))
    (is (= [[:db/add -1 :id :b]] (:tx-data second-pass)))
    (is (= schema (:schema (schema/prepare (into a b) opts))))
    (is (facts [:db/add -1 :schema/items [:id :a]]))
    (is (facts [:db/add [:id :a] :name "A"]))
    (is (facts [:db/add [:id :a] :next [:id :b]]))
    (is (facts [:db/add [:id :a] :friends [:id :a]]))
    (is (facts [:db/add [:id :a] :friends [:id :b]]))
    (is (some #(= :schema/value (nth % 2)) tx-data))
    (is (not-any? #(= :id (nth % 2)) tx-data))
    (is (thrown? clojure.lang.ExceptionInfo (schema/prepare a opts)))
    (is (thrown? clojure.lang.ExceptionInfo (schema/prepare-identities (into a a) opts)))
    (is (thrown? clojure.lang.ExceptionInfo
                 (schema/prepare-identities {:friends :b} opts (:inference first-pass))))
    (doseq [prepare [schema/prepare-identities schema/prepare-content]]
      (is (thrown? clojure.lang.ExceptionInfo (prepare a (assoc opts :datom vector))))
      (is (thrown? clojure.lang.ExceptionInfo (prepare a {}))))))
