(ns com.shc.edn-schema.core-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.string :as str]
            [com.shc.edn-schema.core :as schema]))

(def id-keys [:id])

(defn run [objects]
  (schema/prepare {:objects objects} id-keys))

(deftest single-entity
  (let [result (run {{:id 1} {:name "root" :count 42}})
        entities (:entities result)
        schema (:schema result)]
    (is (= 1 (count entities)))
    (is (= 1 (get-in entities [0 :id])))
    (is (= "root" (get-in entities [0 :name])))
    (is (= :db.unique/identity (get-in schema [:id :db/unique])))))

(deftest identity-map-becomes-ref
  (let [result (run {{:id 1} {:name "p"}
                     {:id 2} {:name "c" :parent {:id 1}}})
        entities (:entities result)]
    (is (= 2 (count entities)))
    (let [child (some #(when (= 2 (:id %)) %) entities)]
      (is (neg? (:parent child))))))

(deftest scalar-vector-becomes-children
  (let [result (run {{:id 1} {:box [1.0 2.0 3.0 4.0]}})
        entities (:entities result)
        schema (:schema result)]
    (is (= 5 (count entities)))
    (let [parent (first entities)]
      (is (= 4 (count (:box parent))))
      (is (every? neg? (:box parent))))
    (let [children (rest entities)]
      (is (= [0 1 2 3] (mapv :schema/index children)))
      (is (= [1.0 2.0 3.0 4.0] (mapv :schema/value children))))
    (is (= :db.type/ref (get-in schema [:box :db/valueType])))
    (is (nil? (get schema :schema/value)))))

(deftest ref-vector-adds-index
  (let [result (run {{:id 1} {:name "r" :kids [{:id 2} {:id 3}]}
                     {:id 2} {:name "a"}
                     {:id 3} {:name "b"}})
        entities (:entities result)]
    (let [a (some #(when (= 2 (:id %)) %) entities)
          b (some #(when (= 3 (:id %)) %) entities)]
      (is (= 0 (:schema/index a)))
      (is (= 1 (:schema/index b))))))

(deftest nested-map-becomes-child
  (let [result (run {{:id 1} {:config {:width 100 :height 200}}})
        entities (:entities result)
        schema (:schema result)]
    (is (= 2 (count entities)))
    (is (neg? (:config (first entities))))
    (is (= 100 (:width (second entities))))
    (is (= :db.type/ref (get-in schema [:config :db/valueType])))))

(deftest type-conflict-widens-to-schemaless
  (let [result (run {{:id 1} {:foo "hello"}
                     {:id 2} {:foo 42}})
        schema (:schema result)]
    (is (= 2 (count (:entities result))))
    ;; Cross-entity type differences widen to schemaless
    (is (nil? (get schema :foo)))))

(deftest heterogeneous-vector-decomposes
  (let [result (run {{:id 1} {:mixed [1 "hello"]}})
        entities (:entities result)]
    ;; Mixed vectors are legitimate; decompose into child entities
    (is (= 3 (count entities)))
    (let [parent (first entities)]
      (is (= 2 (count (:mixed parent)))))
    (let [children (vec (rest entities))]
      (is (= 1 (get-in children [0 :schema/value])))
      (is (= "hello" (get-in children [1 :schema/value]))))))

(deftest schema-value-mixed-types-ok
  (let [result (run {{:id 1} {:box [1.0 2.0] :tags ["a" "b"]}})
        entities (:entities result)]
    (is (= 5 (count entities)))))

(deftest empty-vector-passes-through
  (let [result (run {{:id 1} {:empty []}})
        entities (:entities result)]
    (is (= 1 (count entities)))
    (is (= [] (:empty (first entities))))))

(deftest scalar-then-vector-widens-to-schemaless
  (let [result (run {{:id 1} {:foo 42}
                     {:id 2} {:foo [1 2 3]}})
        schema (:schema result)]
    (is (= 5 (count (:entities result))))
    ;; Cross-entity scalar-vs-vector widens to schemaless
    (is (nil? (get schema :foo)))))

(deftest vector-of-vectors
  (let [result (run {{:id 1} {:matrix [[1 2] [3 4]]}})
        entities (:entities result)
        schema (:schema result)]
    (is (= 7 (count entities)))
    (let [parent (first entities)]
      (is (= 2 (count (:matrix parent))))
      (is (every? neg? (:matrix parent))))
    ;; Outer children have :schema/index and :matrix (recursive)
    (let [outers (filter #(and (contains? % :matrix)
                               (not= -1 (:db/id %))
                               (contains? % :schema/index)
                               (every? neg? (:matrix %)))
                         entities)]
      (is (= 2 (count outers))))
    ;; Leaf children have :schema/index and :schema/value
    (let [leaves (filter #(contains? % :schema/value) entities)]
      (is (= 4 (count leaves)))
      (is (= [1 2 3 4] (sort (map :schema/value leaves)))))
    (is (= :db.type/ref (get-in schema [:matrix :db/valueType])))
    (is (= :db.cardinality/many (get-in schema [:matrix :db/cardinality])))))

(deftest library-has-no-datalevin-import
  (is (not-any? #(str/includes? (str %) "datalevin")
                (map str (vals (ns-aliases 'com.shc.edn-schema.core))))))
