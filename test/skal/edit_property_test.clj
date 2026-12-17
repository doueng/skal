(ns skal.edit-property-test
  "Property tests for the editor and the key codec (test.check style: generators
  live in skal.gens.editor, shared harness in skal.pbt)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [skal.edit :as e]
            [skal.gens.editor :as g]
            [skal.keys :as k]
            [skal.pbt :as pbt]
            [skal.width :as width]))

(defn- valid-utf16?
  "True when s contains no unpaired UTF-16 surrogates."
  [^String s]
  (let [n (count s)]
    (loop [i 0]
      (if (>= i n)
        true
        (let [c (int (.charAt s i))]
          (cond
            (<= 0xD800 c 0xDBFF)
            (and (< (inc i) n)
                 (let [d (int (.charAt s (inc i)))]
                   (<= 0xDC00 d 0xDFFF))
                 (recur (+ i 2)))
            (<= 0xDC00 c 0xDFFF) false
            :else (recur (inc i))))))))

(defn- clusters-of [^String s]
  (let [n (count s)]
    (loop [i 0 acc []]
      (if (>= i n)
        acc
        (let [j (width/next-boundary s i)]
          (recur j (conj acc (subs s i j))))))))

(defn run-session [{:keys [buf cur history steps ring-size]}]
  (reductions (fn [st [kind x]]
                (case kind
                  :type (e/sync st (str (subs (:buf st) 0 (:cur st)) x (subs (:buf st) (:cur st))) (+ (:cur st) (count x)))
                  :act (e/step st x {:history history :ring-size ring-size})))
              (e/state buf cur) steps))

(deftest editor-keeps-its-invariants
  (pbt/check!
   (prop/for-all [c g/gen-session]
     (let [states (run-session c)
           ring-size (:ring-size c)]
       (pbt/reached! (str/includes? (:buf c) "\n") :multiline)
       (pbt/reached! (some #(> (int %) 127) (:buf c)) :utf8)
       (pbt/reached! (some #(>= (count (:kill %)) ring-size) states) :ring-full)
       (pbt/reached! (some #(= :yank-pop (:last %)) states) :yank-pop)
       (pbt/reached! (some #(= :transpose-chars (:last %)) states) :transpose)
       (pbt/reached! (some #(some? (:signal %)) states) :signal)
       (binding [e/*ring-size* ring-size]
         (and (every? e/ok? states)
              (every? #(<= (count (:kill %)) ring-size) states)
              (every? #(valid-utf16? (:buf %)) states)))))
   {:trials 250 :max-size 60 :ns 'skal.edit-property-test
    :reach #{:multiline :utf8 :ring-full :yank-pop :transpose :signal}}))

(deftest kill-yank-and-ring-oracles
  (pbt/check!
   (prop/for-all [{:keys [buf cur]} g/gen-session]
     (let [kills [:backward-kill-word :kill-word :backward-kill-line :kill-line :backward-kill-bigword :kill-whole-line]]
       (every?
        (fn [kill]
          (let [st (e/step (e/state buf cur) kill)
                killed-len (- (count buf) (count (:buf st)))
                yanked (e/step st :yank)]
            (pbt/reached! (and (= kill :kill-whole-line) (pos? (count buf))) :kill-whole-line)
            (pbt/reached! (and (= kill :backward-kill-word) (pos? killed-len)) :killed-back)
            (pbt/reached! (and (= kill :kill-word) (pos? killed-len)) :killed-fwd)
            (if (zero? killed-len)
              (and (= buf (:buf st)) (empty? (:kill st)))
              (let [top (first (:kill st))
                    ;; Exact killed substring matches buffer delta
                    expected-killed (case kill
                                      (:backward-kill-word :backward-kill-bigword :backward-kill-line)
                                      (subs buf (:cur st) cur)
                                      (:kill-word :kill-line)
                                      (subs buf cur (+ cur killed-len))
                                      :kill-whole-line buf)]
                (and (= expected-killed top)
                     (= buf (:buf yanked))
                     (if (#{:backward-kill-word :backward-kill-bigword :backward-kill-line} kill)
                       (= cur (:cur yanked))
                       true))))))
        kills)))
   {:trials 250 :max-size 60 :ns 'skal.edit-property-test
    :reach #{:kill-whole-line :killed-back :killed-fwd}}))

(deftest consecutive-kills-and-yank-pop
  (pbt/check!
   (prop/for-all [a (gen/fmap #(apply str %) (gen/vector (gen/elements (seq "abc")) 1 6))
                  b (gen/fmap #(apply str %) (gen/vector (gen/elements (seq "def")) 1 6))
                  c (gen/fmap #(apply str %) (gen/vector (gen/elements (seq "ghi")) 1 6))]
     (let [buf (str a " " b " " c)
           ;; Two consecutive backward kills join into one kill-ring entry
           st-joined (-> (e/state buf)
                         (e/step :backward-kill-word)
                         (e/step :backward-kill-word))
           ;; Two separate kills (broken by :backward-char) produce two ring entries
           st-sep (-> (e/state (str a " " b))
                      (e/step :backward-kill-word)
                      (e/step :backward-char)
                      (e/step :backward-kill-word))
           y1 (e/step st-sep :yank)
           y2 (e/step y1 :yank-pop)]
       (pbt/reached! (= 1 (count (:kill st-joined))) :joined)
       (pbt/reached! (= 2 (count (:kill st-sep))) :two-entries)
       (and (= [(str b " " c)] (:kill st-joined))
            (= buf (:buf (e/step st-joined :yank)))
            (= [a b] (:kill st-sep))
            (= (str a " ") (:buf y1))
            (= (str b " ") (:buf y2)))))
   {:trials 150 :max-size 40 :ns 'skal.edit-property-test
    :reach #{:joined :two-entries}}))

(deftest transpose-chars-preserves-graphemes
  (pbt/check!
   (prop/for-all [{:keys [buf cur]} g/gen-session]
     (let [st (e/step (e/state buf cur) :transpose-chars)]
       (pbt/reached! (not= buf (:buf st)) :transposed)
       (pbt/reached! (and (not= buf (:buf st)) (some #(<= 0xD800 (int %) 0xDBFF) buf)) :emoji-transposed)
       (and (e/ok? st)
            (valid-utf16? (:buf st))
            (= (frequencies (clusters-of buf)) (frequencies (clusters-of (:buf st)))))))
   {:trials 300 :max-size 60 :ns 'skal.edit-property-test
    :reach #{:transposed :emoji-transposed}}))

(deftest every-encoding-decodes
  (pbt/check!
   (prop/for-all [c g/gen-chord]
     (let [name (k/chord-name c)
           seqs (k/sequences name)
           csi-seqs (filter #(str/starts-with? % "\u001b[") seqs)]
       (pbt/reached! (contains? k/named-keys (:key c)) :named)
       (pbt/reached! (= "+" (:key c)) :plus)
       (pbt/reached! (boolean (:ctrl c)) :ctrl)
       (pbt/reached! (boolean (:alt c)) :alt)
       (pbt/reached! (boolean (:shift c)) :shift)
       (pbt/reached! (seq csi-seqs) :csi)
       (and (= c (k/parse-chord name))
            (every? (fn [s]
                      (when-let [d (k/decode s)]
                        (contains? (k/sequences d) s)))
                    seqs)
            ;; Modern CSI sequences (CSI u, modifyOtherKeys, CSI 1;m F, CSI n;m~)
            ;; decode back to the EXACT canonical chord name (except shift+tab CSI Z
            ;; which also decodes to shift+tab!).
            (every? (fn [s] (= name (k/decode s))) csi-seqs))))
   {:trials 300 :max-size 60 :ns 'skal.edit-property-test
    :reach #{:named :plus :ctrl :alt :shift :csi}}))

(deftest keys-decode-and-parse-reject-totality
  (pbt/check!
   (prop/for-all [s g/gen-csi-or-garbage]
     (let [d (k/decode s)]
       (pbt/reached! (nil? d) :rejected)
       (pbt/reached! (string? d) :decoded)
       (or (nil? d)
           (and (string? d)
                (= d (str/lower-case d))
                (map? (k/parse-chord d))))))
   {:trials 300 :max-size 60 :ns 'skal.edit-property-test
    :reach #{:rejected :decoded}})
  ;; Specific edge cases for parse-chord & decode
  (pbt/check!
   (prop/for-all [bad (gen/elements ["" "hyper+a" "ctrl+" "+a" "++" "ctrl+foo" "ctrl+++" "alt+ctrl+"])]
     (try (k/parse-chord bad) false
          (catch clojure.lang.ExceptionInfo _ (pbt/reached! :bad-chord))))
   {:trials 50 :ns 'skal.edit-property-test :reach #{:bad-chord}})
  (pbt/check!
   (prop/for-all [ch (gen/elements (seq "ABCDEFGHIJKLMNOPQRSTUVWXYZ"))]
     (let [c (k/parse-chord (str ch))]
       (and (= (str/lower-case (str ch)) (:key c))
            (true? (:shift c))
            (= (str "shift+" (str/lower-case (str ch))) (k/decode (str ch))))))
   {:trials 40 :ns 'skal.edit-property-test}))
