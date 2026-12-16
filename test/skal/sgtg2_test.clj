(ns skal.sgtg2-test
  (:require [clojure.test :refer [deftest is testing]]
            [skal.sgtg2 :as sgtg2]))

(deftest table-desc-and-value-checkpoint-roundtrip
  (testing "table->desc produces TableDesc with sticky header + body spans"
    (let [rows [{:name "segel" :size 2048} {:name "kaj" :size 1024}]
          res (sgtg2/table->desc rows {:table-id 7 :sort-col 1 :sort-desc true})]
      (is (= 7 (get-in res [:table :table-id])))
      (is (= 2 (get-in res [:table :col-count])))
      (is (= 2 (get-in res [:table :vis-rows])))
      (is (= 6 (count (:spans res))))
      (is (= 1 (:layer (first (:spans res)))))
      (is (= 0 (:layer (nth (:spans res) 2))))))

  (testing "persist-values! and restore-values! rehydrate *1..*3 across reboot"
    (let [tmp (str "/tmp/skal-sgtg2-test-" (System/nanoTime) ".edn")
          rows [{:name "a.zig" :size 4096} {:name "b.zig" :size 512}]]
      (try
        (sgtg2/persist-values! {:v1 rows :v2 {:k 42} :v3 [1 2 3]} tmp)
        (let [restored (sgtg2/restore-values! tmp)]
          (is (= rows (:v1 restored)))
          (is (= {:k 42} (:v2 restored)))
          (is (= [1 2 3] (:v3 restored)))
          (is (= ["name" "size"] (get-in restored [:table :cols]))))
        (finally
          (.delete (java.io.File. tmp)))))))
