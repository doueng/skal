(ns skal.gens.pipeline
  "Generators for two-stage pipelines across skal's value-to-bytes boundary
  (test.check style; the properties are in skal.pipeline-property-test).
  Constructs valid cross-boundary pairs directly without such-that."
  (:require [clojure.test.check.generators :as gen]))

(def gen-program-producer
  (gen/one-of [(gen/return [:yes nil])
               (gen/fmap (fn [n] [:seq n]) (gen/choose 0 40))]))

(def gen-clj-producer
  (gen/one-of [(gen/return [:range nil])
               (gen/fmap (fn [n] [:range-n n]) (gen/choose 0 40))]))

(def gen-k
  (gen/frequency [[1 (gen/return 0)]
                  [4 (gen/choose 1 30)]]))

(def gen-case
  (gen/one-of
   [(gen/let [p gen-program-producer
              kind (gen/elements [:head :take])
              k gen-k
              tag (gen/choose 100000 999999)]
      {:producer p :consumer [kind k] :tag tag})
    (gen/let [p gen-clj-producer
              k gen-k
              tag (gen/choose 100000 999999)]
      {:producer p :consumer [:head k] :tag tag})]))
