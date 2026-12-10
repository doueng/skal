#!/usr/bin/env snabb
;; Drive a shell in a pseudo-terminal, answering terminal queries the way
;; Ghostty does, and time what the user feels.
;;
;;   pty.clj prompt MARKER -- CMD...   ms from exec to the first prompt (MARKER seen)
;;   pty.clj ready MARKER -- CMD...    ms until the editor's own prompt, after skal's
;;                                     instant prompt is erased (\r ESC[nA ESC[J)
;;   pty.clj echo MARKER -- CMD...     ms from writing a key to seeing it echoed
;;   pty.clj script MARKER FILE -- CMD...  run a scripted session (tests), print the screen bytes
;;
;; MARKER takes escapes such as '\u00a0  '. Output is JSON. The screen is
;; kept as bytes, here a string of one char per byte (ISO-8859-1), so
;; searching it is byte for byte.
(ns pty
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [snabb.pty :as pty]))

(def latin1 "ISO-8859-1")
(defn- ->b [^String s] (String. (.getBytes s "UTF-8") latin1))
(defn- now [] (/ (System/nanoTime) 1e9))

(def queries
  [[#"\x1b\[0?c" "\u001b[?62;22c"]   ; DA1
   [#"\x1b\[6n" "\u001b[1;1R"]       ; cursor position
   [#"\x1b\[\?(\d+)\$p" :decrqm]     ; DECRQM: reply 'not recognised'
   [#"\x1b\[\?u" nil]])                ; kitty keyboard: not supported

(defn session
  "CMD on a 40 by 120 terminal. Options: :extra-env (a map) and :dir."
  ([cmd] (session cmd {}))
  ([cmd {:keys [extra-env dir]}]
   (let [t0 (now)
         env (merge (into {} (System/getenv)) extra-env
                    {"TERM" "xterm-256color" "COLUMNS" "120" "LINES" "40"})]
     {:t0 t0 :p (pty/spawn cmd {:rows 40 :cols 120 :env env :dir dir}) :buf (StringBuilder.) :answered (volatile! 0)})))

(defn- send! [s ^String b] (pty/write (:p s) (.getBytes b latin1)))

(defn pump
  "Reads once, waiting up to TIMEOUT s: false when nothing came. Throws
  ::eof once the program has gone."
  [{:keys [p ^StringBuilder buf answered] :as s} timeout]
  (let [data (pty/read p {:timeout-ms (max 0 (long (* timeout 1000)))})]
    (cond (nil? data) (throw (ex-info "eof" {::eof true}))
          (zero? (alength ^bytes data)) false
          :else
          (let [new (String. ^bytes data latin1)
                _ (.append buf new)
                fresh (subs (str buf) @answered)]
            (doseq [[rx reply] queries
                    m (re-seq rx fresh)]
              (cond (= reply :decrqm) (send! s (str "\u001b[?" (second m) ";0$y"))
                    reply (send! s reply)))
            (vreset! answered (.length buf))
            true))))

(defn- eof? [e] (::eof (ex-data e)))
(defn- tail [s n] (let [b (str (:buf s))] (pr-str (subs b (max 0 (- (count b) n))))))

(defn wait-for
  ([s needle] (wait-for s needle 10.0 0))
  ([s needle timeout start]
   (let [end (+ (now) timeout)]
     (loop []
       (if (str/includes? (subs (str (:buf s)) (min start (.length ^StringBuilder (:buf s)))) needle)
         (now)
         (let [left (- end (now))]
           (when (<= left 0)
             (throw (ex-info (str (pr-str needle) " not seen; tail=" (tail s 400)) {})))
           (try (pump s left)
                (catch Exception e
                  (if (eof? e) (throw (ex-info (str "exited; output=" (tail s 2000)) {})) (throw e))))
           (recur)))))))

(defn close! [s] (pty/close (:p s)))

(defn marker-bytes
  "MARKER's escapes (\\uXXXX, \\xXX, \\n, \\t, \\r, \\e, \\\\) decoded, as UTF-8 bytes."
  [m]
  (->b (str/replace m #"\\(u[0-9a-fA-F]{4}|x[0-9a-fA-F]{2}|[ntre\\])"
                    (fn [[_ e]]
                      (case (first e)
                        (\u \x) (str (char (Integer/parseInt (subs e 1) 16)))
                        \n "\n" \t "\t" \r "\r" \e "\u001b" \\ "\\")))))

(defn- ms [t s] (/ (Math/round (* (- t (:t0 s)) 1000 100)) 100.0))

(defn- median [xs]
  (let [v (vec (sort xs)) n (count v)]
    (if (odd? n) (v (quot n 2)) (/ (+ (v (dec (quot n 2))) (v (quot n 2))) 2))))

(defn- round2 [x] (/ (Math/round (* x 100)) 100.0))

(defn -main [& args]
  (let [[mode marker & rest] args
        marker (marker-bytes marker)
        [script rest] (if (= mode "script") [(first rest) (next rest)] [nil rest])
        cmd (vec (next (drop-while #(not= "--" %) rest)))
        s (session cmd)]
    (try
      (let [t (wait-for s marker)]
        (case mode
          "ready"
          (let [end (+ (now) 10.0)
                t (loop []
                    (let [b (str (:buf s))
                          m (re-matcher #"\r(\x1b\[\d+A)?\x1b\[J" b)]
                      (cond (and (.find m) (str/includes? (subs b (.end m)) marker)) (now)
                            (> (now) end) (throw (ex-info (str "no redraw; tail=" (tail s 400)) {}))
                            :else (do (pump s (- end (now))) (recur)))))]
            (println (json/generate-string {:ready_ms (ms t s)})))
          "prompt" (println (json/generate-string {:prompt_ms (ms t s)}))
          "echo"
          (do (Thread/sleep 500)        ; let background loading finish
              (pump s 0.05)
              (send! s (->b "ls | (filter #(> (:size %) 10240)) | (sort-by :size) | reverse && echo "))
              (Thread/sleep 300) (pump s 0.2)
              (let [lat (vec (for [i (range 40)]
                               (let [ch (str (char (+ (int \a) (mod i 26))))
                                     mark (.length ^StringBuilder (:buf s))
                                     t1 (now)
                                     _ (send! s ch)
                                     t2 (wait-for s ch 5.0 mark)]
                                 (Thread/sleep 20) (pump s 0.01)
                                 (* (- t2 t1) 1000))))]
                (println (json/generate-string {:echo_ms_median (round2 (median lat))
                                                :echo_ms_p95 (round2 ((vec (sort lat)) (dec (int (* (count lat) 0.95)))))}))))
          "script"
          (do (doseq [st (json/parse-string (slurp script))]
                (when (contains? st "send") (send! s (->b (st "send"))))
                ;; TIOCSWINSZ on the master: the kernel sends SIGWINCH.
                (when-let [[rows cols] (st "resize")] (pty/resize (:p s) rows cols))
                (when-let [z (st "sleep")] (Thread/sleep (long (* z 1000))))
                (when (contains? st "expect")
                  (wait-for s (->b (st "expect")) (double (get st "timeout" 10.0)) (get st "from" 0))))
              (try (pump s 0.2) (catch Exception e (when-not (eof? e) (throw e))))
              (let [out System/out]
                (.write out (.getBytes (str (:buf s)) latin1))
                (.flush out)))))
      (finally (close! s)))))

(when (= *file* (System/getProperty "babashka.file"))
  (apply -main *command-line-args*))
