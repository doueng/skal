(ns skal.dirs-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [skal.dirs :as d]
            [skal.pbt :as pbt]))

(deftest walk-back-and-forth
  (let [s (-> {:cwd "/a" :back [] :fwd []} (d/visit "/b") (d/visit "/c"))]
    (is (= "/b" (:cwd (d/prev s))))
    (is (= "/a" (:cwd (d/prev (d/prev s)))))
    (is (nil? (d/prev (d/prev (d/prev s)))))
    (is (= s (d/next (d/prev s))))
    (is (nil? (d/next s)))
    (is (= [] (:fwd (d/visit (d/prev s) "/x"))) "cd clears the forward list")))

(deftest dots-climb
  (is (= ".." (d/dots "..")))
  (is (= "../.." (d/dots "...")))
  (is (nil? (d/dots ".")))
  (is (nil? (d/dots "..x"))))

(def ^:private distinct-dirs (mapv #(str "/dir-" %) (range 35)))

(def ^:private gen-action
  (gen/frequency
   [[6 (gen/tuple (gen/return :visit) (gen/elements distinct-dirs))]
    [2 (gen/return [:prev])]
    [2 (gen/return [:next])]]))

(defn- apply-action [s [op arg]]
  (case op
    :visit (d/visit s arg)
    :prev (or (d/prev s) s)
    :next (or (d/next s) s)))

(deftest prev-next-round-trip-and-eviction
  (pbt/check!
   (prop/for-all [actions (gen/vector gen-action 0 60)]
     (let [states (reductions apply-action {:cwd "/start" :back [] :fwd []} actions)
           visits (count (filter #(= :visit (first %)) actions))
           evicted? (some #(and (= d/keep-dirs (count (:back %))) (> visits d/keep-dirs)) states)]
       (pbt/reached! evicted? :evicted)
       (every? (fn [s]
                 (let [p (d/prev s)
                       n (d/next s)]
                   (pbt/reached! (some? p) :prev-hit)
                   (pbt/reached! (nil? p) :prev-nil)
                   (pbt/reached! (some? n) :next-hit)
                   (pbt/reached! (nil? n) :next-nil)
                   (and (<= (count (:back s)) d/keep-dirs)
                        (<= (count (:fwd s)) d/keep-dirs)
                        (or (nil? p) (= s (d/next p)))
                        (or (nil? n) (= s (d/prev n))))))
               states)))
   {:trials 200 :max-size 60 :ns 'skal.dirs-test
    :reach #{:evicted :prev-hit :prev-nil :next-hit :next-nil}}))

(deftest visit-clears-forward-history-when-dir-changes
  (pbt/check!
   (prop/for-all [actions (gen/vector gen-action 1 40)
                  dir (gen/elements distinct-dirs)]
     (let [s (reduce apply-action {:cwd "/start" :back [] :fwd []} actions)
           s' (d/visit s dir)]
       (pbt/reached! (and (seq (:fwd s)) (not= dir (:cwd s))) :cleared-fwd)
       (if (= dir (:cwd s))
         (= s s')
         (and (= dir (:cwd s'))
              (= [] (:fwd s'))
              (<= (count (:back s')) d/keep-dirs)))))
   {:trials 200 :max-size 40 :ns 'skal.dirs-test
    :reach #{:cleared-fwd}}))
