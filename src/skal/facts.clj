(ns skal.facts
  "Cross-system Datalog queries, reactive watches, and privacy-safe shell
   telemetry/checkpoints over virke.facts (snabb.facts)."
  (:require [clojure.string :as str]))

(defonce ^:private ring-handle (atom nil))
(defonce ^:private ring-tried? (atom false))

(defn available? []
  (boolean (find-ns 'snabb.facts)))

(defn- fvar [sym]
  (when-let [ns-obj (find-ns 'snabb.facts)]
    (ns-resolve ns-obj sym)))

(defn- ensure-ring! []
  (when (and (available?) (not= "1" (System/getenv "VIRKE_FACTS_DISABLE")))
    (or @ring-handle
        (when-not @ring-tried?
          (reset! ring-tried? true)
          (try
            (let [rh ((fvar 'ring-open) "skal" 7)]
              (reset! ring-handle rh)
              rh)
            (catch Throwable _ nil))))))

(defn- pane-entity []
  (when-let [eid-fn (fvar 'entity-id)]
    (eid-fn "skal/pane" (or (System/getenv "KAJ_PANE")
                            (str "pid-" (.pid (java.lang.ProcessHandle/current)))))))

(defn allowed-env
  "Filters ENV map strictly to the virke.facts allowlist (never tokens/secrets)."
  [env]
  (if-let [ok? (fvar 'allowed-env?)]
    (into {} (filter (fn [[k _]] (and (string? k) (ok? k))) env))
    (select-keys env ["PWD" "GUIX_ENVIRONMENT" "TERM" "EDITOR" "WAYLAND_DISPLAY" "SHELL" "LANG"])))

(defn emit-cwd!
  "Emit shell cwd + allowlisted env snapshot to virke.facts SPSC ring."
  [cwd env]
  (when-let [rh (ensure-ring!)]
    (when-let [push! (fvar 'ring-push!)]
      (let [eid (pane-entity)]
        (try
          (push! rh eid :skal/cwd (str cwd) :keyframe)
          (push! rh eid :skal/env-allowlist (allowed-env env) :keyframe)
          (when-let [gp (get env "GUIX_ENVIRONMENT")]
            (push! rh eid :skal/guix-profile gp :keyframe))
          (catch Throwable _ nil))))))

(defn emit-cmd!
  "Emit command completion timing and exit code (never raw secret env) to SPSC ring."
  [cwd exit-code duration-ms]
  (when-let [rh (ensure-ring!)]
    (when-let [push! (fvar 'ring-push!)]
      (let [eid (pane-entity)]
        (try
          (push! rh eid :skal/cmd-exit (long exit-code))
          (push! rh eid :skal/cmd-ms (long duration-ms))
          (push! rh eid :skal/cwd (str cwd))
          (catch Throwable _ nil))))))

(defn q
  "Run a Datalog query over the mmap'd virke.facts store."
  ([query-map]
   (if-let [qf (fvar 'q)] (qf query-map) (throw (ex-info "snabb.facts not available" {}))))
  ([handle query-map]
   (if-let [qf (fvar 'q)] (qf handle query-map) (throw (ex-info "snabb.facts not available" {})))))

(defn watch
  "Reactive zero-polling watch over factd commits."
  [opts callback]
  (if-let [wf (fvar 'watch)] (wf opts callback) (throw (ex-info "snabb.facts not available" {}))))

(defn status []
  (when-let [sf (fvar 'status)] (sf)))

(defn frame-drops
  "Convenience cross-system Datalog query: segel frame drops (>16.6ms) correlated
   with memory PSI stalls (>20ms), concurrent varv tools, and eko spans within +-2s."
  ([] (frame-drops "2h"))
  ([since]
   (q {:find  '[?t ?draw-us ?psi ?tool ?eko-ms]
       :since since
       :where '[[?f :segel/frame-draw-us ?draw-us ?t]
                [(> ?draw-us 16600)]
                [?h :obs/psi-some-ms ?psi ?th]
                [(near? ?t ?th 2000)]
                [(> ?psi 20)]
                [(optional [?v :varv/tool-name ?tool ?tv] [(near? ?t ?tv 2000)])]
                [(optional [?e :eko/span-ms ?eko-ms ?te] [(near? ?t ?te 2000)])]]})))
