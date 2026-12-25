# edn-schema

Convert EDN to a schema and transaction data with Clojure alone. The caller
chooses the storage library, database location, and connection lifetime.

```clojure
(require '[com.shc.edn-schema.core :as schema])
(def data {:item/name "Torch" :item/weights [1 1 2] :item/active true})
(def prepared (schema/prepare data))
```

## Transactions

In an application that depends on Datalevin, use the returned schema when
creating a connection. The transaction uses negative temporary IDs. The
transaction report resolves the root temporary ID `-1`.

```clojure
(require '[datalevin.core :as d])
(let [{:keys [schema tx-data]} prepared
      conn (d/create-conn "data/items" schema)]
  (try
    (let [report (d/transact! conn tx-data)
          root (get (:tempids report) -1)]
      (schema/read-tree schema (d/datoms (d/db conn) :eav) root))
    (finally (d/close conn))))
```

## Bulk loading a new database

Supply a three-argument constructor to emit bulk facts with positive entity
IDs starting at 1. Only use these IDs for a fresh database. This example
assumes the input graph represents shared links as lists of keys and indexes
relative to its root. Omit `:reference?` for ordinary EDN lists.

```clojure
(let [tree {:children [{:parent '()}]}
      {:keys [schema datoms]} (schema/prepare tree {:reference? list? :datom d/datom})
      conn (d/conn-from-db (d/init-db datoms "data/graph" schema))]
  (try
    (schema/read-tree schema (d/datoms (d/db conn) :eav) 1)
    (finally (d/close conn))))
```

Keyword attributes stay queryable by their original names. Maps with other
keys or reserved `db` and `schema` namespaces use key/value entries.
Ordered children carry `:schema/index`. Scalar items use `:schema/value`.
The other `schema` attributes distinguish collection types, empty values,
nil and shared links. No serialized copy is stored. Infer a schema over the
whole dataset for fields with mixed shapes. Reading the whole tree scans the
supplied facts, so use queries for individual fields.

The original `(schema/prepare {:objects objects} identity-keys)` API still
returns `:schema` and `:entities` for callers with explicit identity maps.

## Linking named entities

Use `:identity-key` to index keyword identifiers within one complete input.
List only fields that refer to those entities in `:reference-attributes`.
Other keyword values remain data even when they happen to equal an identifier.

```clojure
(def catalog [{:db/ident :product/apple :product/name "Apple"}
              {:basket/items #{:product/apple}}])
(def linked (schema/prepare catalog
              {:identity-key :db/ident
               :reference-attributes #{:basket/items}}))
```

A keyword links to one entity. A set links to many, including the empty set.
Forward references, self references and cycles are allowed. The identity
attribute gets a unique-value constraint. Missing targets, duplicate identities,
mixed cardinalities and invalid keys throw before transaction. By default, supply definitions
in the same input as their references. Use fresh storage for a complete snapshot.
This option does not implement incremental upserts.

Use maps with ordinary keyword keys for entities. The selected identity key can
also be `:db/ident`. Other reserved keys are still reserved. Keep ordered data
in vectors outside the declared reference attributes. `read-tree` restores
keyword links without traversing cycles. Both transaction and bulk modes support
these options. Without them, the ordinary arbitrary-EDN behavior is unchanged.

## References across transactions

Use two passes for batches that can refer to each other. Supply a unique
identity attribute in the database before writing the first batch. Reject
duplicate owners across batches before asserting their identity, including
when the store would otherwise upsert. The library checks duplicates inside
each batch. Use the same options and unchanged data in both passes.

```clojure
(def opts {:identity-key :db/ident :reference-attributes #{:next}})
(def a [{:db/ident :entry/a :next :entry/b}])
(def b [{:db/ident :entry/b :next :entry/a}])

(def first-batch (schema/prepare-identities a opts))
(def second-batch (schema/prepare-identities b opts (:inference first-batch)))
;; Transact each batch's :tx-data separately, then install the final :schema.
(def inference (:inference second-batch))
(:tx-data (schema/prepare-content a opts inference))
(:tx-data (schema/prepare-content b opts inference))
```

Each first-pass call returns only the current identity assertions, a
cumulative schema and an inference summary. Retain only the summary between
batches. This preserves conflicts and cardinalities across batches even
when a field first appears as a scalar and later requires a reference.
In the second pass, use the same final summary for every batch. Transact
each result independently. The database resolves lookup refs for named
subjects, containment edges and declared links. Other entities use local
tempids. The caller owns transaction boundaries and recovery.

For a new record that refers only to previously stored definitions,
`prepare-content` also works on its own.

```clojure
(schema/prepare-content {:basket/items #{:product/apple}}
                        {:identity-key :db/ident
                         :reference-attributes #{:basket/items}})
```

This emits a reference to `[:db/ident :product/apple]`. A missing target
fails at transaction time. Include referenced identity facts when calling
`read-tree`. Use ordinary `prepare` for a self-contained graph, strict
missing-target checks before transaction, or a fresh bulk load. Splitting
a graph does not make replaying anonymous children idempotent.
