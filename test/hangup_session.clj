#!/usr/bin/env snabb
;; Closing the pane (SIGHUP) or SIGTERM ends skal and every job it started:
;; a background job, a stopped one and the one in the foreground
;; (verify/quint/jobs.qnt, hangup). Run from the project root by ./check.sh.
(ns hangup-session
  (:require [babashka.process :as p]
            [clojure.string :as str]
            [snabb.pty :as spty]))

(load-file "bench/pty.clj")

(def mark (String. (.getBytes "\u00a0  " "UTF-8") "ISO-8859-1"))
(defn- sleep [s] (Thread/sleep (long (* s 1000))))
(defn- fail! [msg] (binding [*out* *err*] (println msg)) (System/exit 1))

(defn sleeps [tag]
  (for [l (str/split-lines (:out (p/sh "ps" "-eo" "pid,args")))
        :when (str/ends-with? (str/trimr l) (str "sleep " tag))]
    (parse-long (first (str/split (str/trim l) #"\s+")))))

(defn run [how tag]
  (let [s (pty/session ["snabb" "-cp" "src" "-m" "skal.main"])
        p (:p s)]
    (try
      (pty/wait-for s mark) (sleep 0.8)
      (pty/send! s (str "sleep " tag " &\r")) (pty/wait-for s "[1] " 10 0)
      (pty/send! s (str "sleep " tag "\r")) (sleep 0.8)
      (pty/send! s "\u001a") (pty/wait-for s "stopped" 10 0)
      (pty/send! s (str "sleep " tag "\r")) (sleep 0.8)
      (let [before (vec (sleeps tag))]
        (when (not= 3 (count before))
          (fail! (format "%s: wanted 3 jobs, saw %s" how (pr-str before)))))
      (if (= how "hangup") (spty/hangup p) (spty/kill p :term))
      (spty/wait p {:timeout-ms 5000})
      (sleep 0.3)
      (let [left (vec (sleeps tag))]
        (doseq [pid left] (p/sh "kill" "-KILL" (str pid)))
        (when (seq left)
          (fail! (format "%s: jobs outlived the shell: %s" how (pr-str left)))))
      (finally
        (spty/kill p :kill)
        (spty/wait p {:timeout-ms 5000})))))

(run "hangup" "311")
(run "SIGTERM" "312")
(println "hangup ok")
