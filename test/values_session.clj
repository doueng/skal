#!/usr/bin/env snabb
;; *1, *2 and *3 survive a restart of the shell in a kaj pane, and what is
;; saved is what varv's phone page reads. Real skals in a pty, with a state
;; folder of their own; the only stand-in is kaj, by the KAJ_PANE it sets.
;; Each case types generated lines and holds the pane's file, after every
;; line, against a model of the last three values; then a second skal, in
;; another pane, gets the file by --restore-values as kaj starts it.
;; Run from the project root by ./check.sh. PBT_SEED replays a failure;
;; PBT_TRIALS=40 is the longer soak.
(ns values-session
  (:require [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [snabb.pty :as spty]))

(load-file "bench/pty.clj")

(def mark (String. (.getBytes "\u00a0  " "UTF-8") "ISO-8859-1"))
(def reached (atom #{}))

(def gen-scalar
  (gen/one-of [gen/small-integer gen/boolean (gen/return nil)
               (gen/elements [:ok :a/b "" "two words" "q\"uote" "å∀" 'sym 1.5])]))

;; A key EDN cannot spell, as (keyword "First Name") from a JSON header.
(defn gen-row-with [odd-key?]
  (gen/let [size gen/small-integer, v gen-scalar, odd? odd-key?]
    (cond-> {:name "n" :size size :v v} odd? (assoc (keyword "First Name") v))))
(def gen-row (gen-row-with (gen/frequency [[3 (gen/return false)] [1 (gen/return true)]])))

(def gen-value
  (gen/one-of [gen-scalar
               (gen/vector gen-row 1 4)
               (gen/vector gen-scalar 0 5)
               (gen/map (gen/elements [:a :b "c"]) gen-scalar {:max-elements 3})
               (gen/set gen/small-integer {:max-elements 4})]))

(def gen-line
  (gen/frequency [[5 (gen/fmap #(vector :value %) gen-value)]
                  [2 (gen/fmap #(vector :lazy %) (gen/vector gen-row 1 4))]
                  [1 (gen/return [:endless])]
                  [1 (gen/return [:throw])]
                  [1 (gen/return [:program])]]))

(defn code
  "Source for value v. Keywords EDN cannot spell are made by a call."
  [v]
  (cond (map? v) (str "(hash-map " (str/join " " (mapcat (fn [[k x]] [(code k) (code x)]) v)) ")")
        (vector? v) (str "[" (str/join " " (map code v)) "]")
        (= v (keyword "First Name")) "(keyword \"First Name\")"
        (symbol? v) (str "'" v)
        :else (pr-str v)))

(defn source [[op v]]
  (case op
    ;; A bare 1 or :ok would be looked up as a program.
    :value (str "(do " (code v) ")")
    :lazy (str "(map identity " (code v) ")")
    :endless "(iterate inc 0)"
    :throw "(throw (ex-info \"boom\" {}))"
    :program "true"))

(defn as-saved [v]
  (cond (map? v) (into {} (map (fn [[k x]] [(if (= k (keyword "First Name")) "First Name" k) (as-saved x)])) v)
        (vector? v) (mapv as-saved v)
        :else v))

(defn after
  "The last three values, newest first, once a line has run."
  [slots [op v]]
  (case op
    (:value :lazy) (vec (take 3 (cons (as-saved v) slots)))
    :endless (vec (take 3 (cons ::endless slots)))
    slots))

(defn same? [want got]
  (if (= want ::endless)
    ;; What was printed and no more: at least a screen of it, never the 10000 cap.
    (and (vector? got) (<= 20 (count got) 1000) (= got (vec (range (count got)))))
    (= want got)))

(defn rows [v] (when (and (vector? v) (map? (first v))) v))

(defn table-ok?
  "The phone's table card: a column per key and a row per row of *1."
  [{:keys [v1 table]}]
  (if-let [rs (rows v1)]
    (and (= (set (:cols table)) (set (map #(if (keyword? %) (name %) %) (mapcat keys rs))))
         (= (count rs) (:total table) (count (:rows table))))
    (nil? table)))

(defn shell [dir pane args]
  (pty/session (into ["snabb" "-cp" "src" "-m" "skal.main"] args)
               {:extra-env {"KAJ_PANE" pane "KAJ_NATIVE_FD" "" "XDG_STATE_HOME" (str dir "/state")
                            "XDG_DATA_HOME" (str dir "/data") "XDG_CONFIG_HOME" (str dir "/none")}}))

(defn values-file [dir pane] (str dir "/state/kaj/values/" pane ".edn"))

(defn enter!
  "Pastes line, which the editor takes as it is, runs it and waits for the
  prompt after it: the marker that follows the echo of a line of its own."
  [s n line]
  (let [done (str "line-" n "-done")]
    (pty/send! s (String. (.getBytes (str "\u001b[200~" line "\u001b[201~\r") "UTF-8") "ISO-8859-1"))
    (pty/send! s (str "echo line-" n "-do\"\"ne\r"))
    (let [from (do (pty/wait-for s done 20.0 0) (str/index-of (str (:buf s)) done))]
      (pty/wait-for s mark 20.0 from))))

(defn end! [s]
  (spty/kill (:p s) :kill)
  (spty/wait (:p s) {:timeout-ms 5000}))

(def failed? (atom false))

(defn read-saved
  "The saved snapshot once ok? holds of it, or what was there after 10 s (1 s
  when shrinking, where nearly every case waits it out)."
  [s file ok?]
  (let [end (+ (System/currentTimeMillis) (if @failed? 1000 10000))]
    (loop []
      (let [got (when (fs/exists? file) (edn/read-string (slurp file)))]
        (if (or (ok? got) (> (System/currentTimeMillis) end))
          got
          (do (pty/pump s 0.02) (recur)))))))

(defn slots-ok? [want got]
  (every? true? (map same? want ((juxt :v1 :v2 :v3) got))))

(defn check-saved! [s file want at]
  ;; Before the first value there is nothing to save.
  (let [ok? #(or (= want [nil nil nil]) (and (slots-ok? want %) (table-ok? %)))
        got (read-saved s file ok?)]
    (when-not (ok? got)
      (throw (ex-info "saved values differ" {:at at :want want :got (dissoc got :explore)})))))

(defn mode [f] (fs/posix->str (fs/posix-file-permissions f)))

(defn survives-restart? [lines]
  (let [dir (str (fs/create-temp-dir {:prefix "skal-values-"}))]
    (try
      (let [s (shell dir "7" [])
            file (values-file dir "7")
            want (try
                   (pty/wait-for s mark 20.0 0)
                   (reduce (fn [slots [n line]]
                             (enter! s n (source line))
                             (let [slots (after slots line)]
                               (check-saved! s file slots [n line])
                               (when (rows (first slots)) (swap! reached conj :table))
                               slots))
                           [nil nil nil] (map-indexed vector lines))
                   (finally (end! s)))]
        (when (fs/exists? file)
          (when-not (= ["rw-------" "rwx------"] [(mode file) (mode (fs/parent file))])
            (throw (ex-info "others can read the values" {:file (mode file) :dir (mode (fs/parent file))})))
          (let [saved (edn/read-string (slurp file))
                s (shell dir "8" ["--restore-values" file])
                out (str dir "/seen.edn")]
            (try
              (pty/wait-for s mark 20.0 0)
              ;; Saved again in the new pane before anything runs there, so
              ;; an idle pane keeps its values through a second restart.
              (check-saved! s (values-file dir "8") want :restored)
              (enter! s 0 (str "(spit " (pr-str out) " (pr-str {:v1 *1 :v2 *2 :v3 *3}))"))
              (let [seen (edn/read-string (slurp out))]
                (when-not (= seen (select-keys saved [:v1 :v2 :v3]))
                  (throw (ex-info "restored values differ" {:want saved :got seen}))))
              (finally (end! s))))
          (swap! reached into (cond-> #{:restored}
                                (some #{::endless} want) (conj :endless)
                                (some (comp #{:lazy} first) lines) (conj :lazy)
                                (some #{[:throw] [:program]} lines) (conj :no-value)
                                (> (count (filter (comp #{:value :lazy :endless} first) lines)) 3) (conj :rotated)
                                (str/includes? (pr-str want) "First Name") (conj :odd-key)))))
      true
      (finally (fs/delete-tree dir)))))

(defn works-without-saving! [what setup pane args complaint]
  (let [dir (str (fs/create-temp-dir {:prefix "skal-values-"}))]
    (try
      (setup dir)
      (let [s (shell dir pane (args dir))]
        (try
          (pty/wait-for s mark 20.0 0)
          (enter! s 0 "(+ 40 2)")
          (enter! s 1 (str "(spit " (pr-str (str dir "/seen")) " *1)"))
          (when-not (= "42" (slurp (str dir "/seen")))
            (throw (ex-info (str what ": *1 is wrong") {})))
          (when-not (str/includes? (str (:buf s)) complaint)
            (throw (ex-info (str what ": not told so") {:want complaint})))
          (when (seq (fs/glob dir "state/kaj/values/*.edn"))
            (when (= pane "") (throw (ex-info (str what ": wrote values") {}))))
          (finally (end! s))))
      (println "  ok" what)
      (finally (fs/delete-tree dir)))))

(def trials (or (some-> (System/getenv "PBT_TRIALS") parse-long) 5))

;; Every case has the lines that reach what the promise is about, so no seed
;; misses one: an endless seq and a lazy table still in *1..*3 at the restart,
;; a key EDN cannot spell, a line without a value, and a value pushed out.
(def gen-lines
  (gen/let [first-two (gen/vector (gen/fmap #(vector :value %) gen-value) 2)
            before (gen/vector gen-line 0 2)
            no-value (gen/elements [[:throw] [:program]])
            row (gen-row-with (gen/return true))
            more (gen/vector gen-row 0 3)
            after (gen/vector gen-line 0 1)]
    (vec (concat first-two before [[:endless] no-value [:lazy (into [row] more)]] after))))

(def session-property
  (prop/for-all [lines gen-lines]
    (try (survives-restart? lines)
         (catch Throwable e
           (when (compare-and-set! failed? false true)
             (println "values: failed, shrinking;" (ex-message e) (pr-str (ex-data e))))
           (throw e)))))

(def must-reach #{:restored :table :endless :lazy :no-value :rotated :odd-key})

(let [seed (or (some-> (System/getenv "PBT_SEED") parse-long) (System/currentTimeMillis))
      r (tc/quick-check trials session-property :seed seed :max-size 20)]
  (when-not (:pass? r)
    (println "values: replay with PBT_SEED=" seed "snabb test/values_session.clj")
    (println "shrunk to" (pr-str (:smallest (:shrunk r))))
    (System/exit 1))
  (when-let [missed (seq (remove @reached must-reach))]
    (println "values: never reached" missed "with seed" seed)
    (System/exit 1))
  (println "  ok" trials "sessions, seed" seed "reached" (sort @reached)))

(works-without-saving! "outside kaj" (fn [_]) "" (constantly []) "")
(works-without-saving! "a state folder that cannot be made" #(spit (str % "/state") "") "7" (constantly []) "")
(works-without-saving! "a damaged file to restore" #(spit (str % "/bad.edn") "{:v1 [1") "7"
                       #(vector "--restore-values" (str % "/bad.edn")) "values not restored from")
(println "values ok")
