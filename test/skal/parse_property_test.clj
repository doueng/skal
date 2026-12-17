(ns skal.parse-property-test
  "Properties of skal.parse, skal.value, and skal.table (generators in
  skal.gens.cmdline, shared harness in skal.pbt)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [skal.gens.cmdline :as g]
            [skal.parse :as parse]
            [skal.pbt :as pbt]
            [skal.table :as table]
            [skal.value :as value]
            [skal.width :as width]))

(defn- part-matches? [[kind s] parsed-part]
  (case kind
    :plain (= {:lit s} parsed-part)
    :single (= {:q s} parsed-part)
    :double (or (= {:q s} parsed-part) (and (= s "") (= {:q ""} parsed-part)))
    :escaped (= {:q s} parsed-part)
    :var (= {:var s} parsed-part)
    :glob (= {:glob s} parsed-part)))

(defn- collapse-double-parts
  "Our generator's :plain/:single/:double/:escaped/:glob/:var render into shell
  words. Adjacent unquoted :plain and :glob merge into a single :glob run in
  shell lexing; quoted/escaped parts must NEVER turn into :glob or :var."
  [gen-word parsed-word]
  (let [gen-tokens (reduce (fn [acc [k s]]
                             (let [prev (peek acc)]
                               (case k
                                 :var (conj acc [:var s])
                                 :glob (if (and prev (= :plain (first prev)))
                                         (assoc acc (dec (count acc)) [:glob (str (second prev) s)])
                                         (if (and prev (= :glob (first prev)))
                                           (assoc acc (dec (count acc)) [:glob (str (second prev) s)])
                                           (conj acc [:glob s])))
                                 :plain (cond
                                          (and prev (= :glob (first prev)))
                                          (assoc acc (dec (count acc)) [:glob (str (second prev) s)])
                                          (and prev (= :plain (first prev)))
                                          (assoc acc (dec (count acc)) [:plain (str (second prev) s)])
                                          :else (conj acc [:plain s]))
                                 ;; :single, :double, :escaped -> quoted text
                                 (if (and prev (= :q (first prev)))
                                   (assoc acc (dec (count acc)) [:q (str (second prev) s)])
                                   (conj acc [:q s])))))
                           [] gen-word)
        got-tokens (reduce (fn [acc p]
                             (let [prev (peek acc)]
                               (cond
                                 (:var p) (conj acc [:var (:var p)])
                                 (:glob p) (conj acc [:glob (:glob p)])
                                 (:lit p) (if (and prev (= :plain (first prev)))
                                            (assoc acc (dec (count acc)) [:plain (str (second prev) (:lit p))])
                                            (conj acc [:plain (:lit p)]))
                                 :else (if (and prev (= :q (first prev)))
                                         (assoc acc (dec (count acc)) [:q (str (second prev) (:q p))])
                                         (conj acc [:q (:q p)])))))
                           [] parsed-word)]
    (= gen-tokens got-tokens)))

(defn- expected-redirs [rs]
  (vec (mapcat (fn [{:keys [kind target]}]
                 (case kind
                   :> [{:fd 1 :op :> :target [{:lit target}]}]
                   :>> [{:fd 1 :op :>> :target [{:lit target}]}]
                   :< [{:fd 0 :op :< :target [{:lit target}]}]
                   :2> [{:fd 2 :op :> :target [{:lit target}]}]
                   :&> [{:fd 1 :op :> :target [{:lit target}]} {:fd 2 :op :dup :target 1}]
                   :dup [{:fd 2 :op :dup :target 1}]))
               rs)))

(defn- stage-matches? [gen-st got-st]
  (if (= :clj (:op gen-st))
    (and (= :clj (:op got-st)) (= (:src gen-st) (:src got-st)))
    (and (= :cmd (:op got-st))
         (= (mapv (fn [[k v]] [k [{:lit v}]]) (:assigns gen-st)) (:assigns got-st))
         (= (expected-redirs (:redirs gen-st)) (:redirs got-st))
         (= (count (:words gen-st)) (count (:words got-st)))
         (every? true? (map collapse-double-parts (:words gen-st) (:words got-st))))))

(defn check-cmdline [case]
  (let [src (g/render case)
        ast (parse/parse src)
        gen-items (:items case)
        got-items (:items ast)]
    (doseq [{:keys [stages then]} gen-items]
      (pbt/reached! then then)
      (doseq [st stages]
        (pbt/reached! (= :clj (:op st)) :clj-stage)
        (when (= :cmd (:op st))
          (pbt/reached! (seq (:assigns st)) :assign)
          (pbt/reached! (seq (:redirs st)) :redir)
          (doseq [w (:words st) [k] w]
            (pbt/reached! k)))))
    (and (= (count gen-items) (count got-items))
         (every? true?
                 (map (fn [gi goti]
                        (and (= (:then gi) (:then goti))
                             (= (count (:stages gi)) (count (get-in goti [:pipeline :stages])))
                             (every? true? (map stage-matches? (:stages gi) (get-in goti [:pipeline :stages])))))
                      gen-items got-items)))))

(deftest render-parse-round-trip
  (pbt/check!
   (prop/for-all [c g/gen-case] (check-cmdline c))
   {:trials 250 :max-size 60 :ns 'skal.parse-property-test
    :reach #{:plain :single :double :escaped :var :glob :assign :redir :clj-stage :and :or :seq :bg}}))

(deftest parse-is-total
  (pbt/check!
   (prop/for-all [s g/gen-text]
     (try
       (let [ast (parse/parse s)]
         (pbt/reached! :parsed)
         (map? ast))
       (catch clojure.lang.ExceptionInfo _
         (pbt/reached! :ex-info)
         true)
       (catch Exception _ false)))
   {:trials 250 :max-size 60 :ns 'skal.parse-property-test
    :reach #{:parsed :ex-info}}))

(deftest incomplete-is-total
  (pbt/check!
   (prop/for-all [s g/gen-text]
     (let [r (parse/incomplete? s)]
       (pbt/reached! r :incomplete-true)
       (pbt/reached! (not r) :incomplete-false)
       (boolean? r)))
   {:trials 250 :max-size 60 :ns 'skal.parse-property-test
    :reach #{:incomplete-true :incomplete-false}}))

(deftest reject-direction-incomplete-and-invalid
  (pbt/check!
   (prop/for-all [s g/gen-incomplete]
     (pbt/reached! (= :clj (parse/classify s)) :clj-incomplete)
     (pbt/reached! (= :shell (parse/classify s)) :shell-incomplete)
     (and (true? (parse/incomplete? s))
          (if (= :shell (parse/classify s))
            (try (parse/parse s) false
                 (catch clojure.lang.ExceptionInfo e (true? (:incomplete (ex-data e)))))
            (false? (parse/clj-balanced? s)))))
   {:trials 120 :max-size 40 :ns 'skal.parse-property-test
    :reach #{:clj-incomplete :shell-incomplete}})
  (pbt/check!
   (prop/for-all [s g/gen-complete-invalid-shell]
     (and (false? (parse/incomplete? s))
          (try (parse/parse s) false
               (catch clojure.lang.ExceptionInfo e (not (:incomplete (ex-data e)))))))
   {:trials 60 :ns 'skal.parse-property-test})
  (pbt/check!
   (prop/for-all [s (gen/elements ["(]" "[)" "{]" "(a [b)]" "())(" ") (" ")" "]"])]
     (and (false? (parse/clj-balanced? s))
          (if (= :clj (parse/classify s))
            (false? (parse/incomplete? s))
            true)))
   {:trials 50 :ns 'skal.parse-property-test}))

(deftest lines-round-trip
  (pbt/check!
   (prop/for-all [ls g/gen-lines
                  with-cb? gen/boolean]
     (let [called (atom 0)
           cb (when with-cb? #(swap! called inc))
           got (vec (value/reader-lines (java.io.BufferedReader. (java.io.StringReader. (value/value->string ls))) cb))]
       (pbt/reached! with-cb? :with-on-end)
       (pbt/reached! (not with-cb?) :nil-on-end)
       (pbt/reached! (empty? ls) :empty-lines)
       (and (= ls got)
            (= (if with-cb? 1 0) @called))))
   {:trials 200 :max-size 60 :ns 'skal.parse-property-test
    :reach #{:with-on-end :nil-on-end :empty-lines}}))

(deftest jsonl-round-trip
  (pbt/check!
   (prop/for-all [rows g/gen-jsonl-rows]
     (pbt/reached! (empty? rows) :empty)
     (pbt/reached! (seq rows) :non-empty)
     (= rows (vec (value/from :jsonl (str/split-lines (value/value->string rows))))))
   {:trials 200 :max-size 60 :ns 'skal.parse-property-test
    :reach #{:empty :non-empty}}))

(deftest table-row-count-and-truncation
  (pbt/check!
   (prop/for-all [rows (gen/not-empty g/gen-rows)
                  max-rows (gen/choose 1 40)
                  color gen/boolean]
     (let [s (table/render rows {:width 120 :max-rows max-rows :color color})
           ls (str/split-lines s)
           shown (min max-rows (count rows))
           truncated? (> (count rows) max-rows)]
       (pbt/reached! truncated? :truncated)
       (pbt/reached! (not truncated?) :full)
       (pbt/reached! color :colored)
       (pbt/reached! (not color) :plain)
       (and (= (count ls) (+ 2 shown (if truncated? 1 0)))
            (str/includes? (second ls) "─")
            (if truncated? (str/includes? (peek ls) "… more") true))))
   {:trials 200 :max-size 60 :ns 'skal.parse-property-test
    :reach #{:truncated :full :colored :plain}}))

(deftest table-display-width-bound
  (pbt/check!
   (prop/for-all [rows (gen/not-empty g/gen-rows)
                  max-rows (gen/choose 1 20)
                  width (gen/choose 40 200)
                  color gen/boolean]
     (let [shown-rows (take max-rows rows)
           ncols (inc (count (table/columns shown-rows)))
           min-needed (+ (* 4 ncols) (* 2 (dec ncols)))
           s (table/render rows {:width width :max-rows max-rows :color color})
           ls (str/split-lines s)
           data-lines (if (> (count rows) max-rows) (pop ls) ls)]
       (pbt/reached! (>= width min-needed) :fits-columns)
       (pbt/reached! (some #(re-find #"[^\x00-\x7f]" %) ls) :non-ascii)
       (if (>= width min-needed)
         (every? #(<= (width/display-width %) width) data-lines)
         true)))
   {:trials 200 :max-size 60 :ns 'skal.parse-property-test
    :reach #{:fits-columns :non-ascii}}))
