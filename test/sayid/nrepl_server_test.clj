(ns sayid.nrepl-server-test
  "Runs the middleware on a real nREPL server and talks to it over a socket, the
  way CIDER does.  The other middleware tests call `wrap-sayid` directly, so they
  can't see a change in nREPL's middleware stack, its sessions or its bencode
  transport."
  (:require [clojure.test :as t]
            [nrepl.core :as nrepl]
            [nrepl.server :as server]
            [sayid.core :as sd]
            [sayid.nrepl-middleware :as mw]
            [sayid.test-ns1]))

(def ^:private ^:dynamic *session* nil)

(defn- with-server
  [f]
  (with-open [srv (server/start-server
                   :handler (server/default-handler #'mw/wrap-sayid))
              conn (nrepl/connect :port (:port srv))]
    (let [session (nrepl/client-session (nrepl/client conn 10000))]
      (try
        (binding [*session* session]
          (f))
        ;; Stopping the server leaves its sessions (and their threads) alive,
        ;; so a rerun in the same JVM would pile them up.
        (finally
          (doall (nrepl/message session {:op "close"})))))))

(defn- with-clean-workspace
  [f]
  (with-out-str (sd/ws-reset!))
  (f)
  (with-out-str (sd/ws-reset!)))

(t/use-fixtures :once with-server)
(t/use-fixtures :each with-clean-workspace)

(defn- request
  "Send MSG on the session and return its responses, combined."
  [msg]
  (nrepl/combine-responses (nrepl/message *session* msg)))

(t/deftest describe-lists-every-sayid-op
  (let [ops (->> (request {:op "describe"}) :ops keys (map name) set)]
    (t/is (every? ops (keys mw/sayid-nrepl-ops)))))

(t/deftest records-a-call-made-over-the-wire
  (t/is (= #{"done"}
           (:status (request {:op "sayid-trace-fn" :action "add-outer"
                              :fn-ns "sayid.test-ns1" :fn-name "func1"}))))
  (t/is (= [":a"]
           (:value (request {:op "eval" :code "(sayid.test-ns1/func1 :a)"}))))
  ;; `nrepl.core` keywordizes the keys of the maps it decodes, nested ones too.
  (let [[call & more] (first (:value (request {:op "sayid-get-workspace-data"})))]
    (t/is (empty? more))
    (t/is (= "sayid.test-ns1/func1" (:name call)))
    (t/is (= "sayid/test_ns1.clj" (:file call)))
    (t/testing "and the recorded file resolves to a URL the client can open"
      (t/is (re-find #"^file:/.*/test/sayid/test_ns1\.clj$"
                     (first (:value (request {:op "sayid-resolve-file"
                                              :file (:file call)}))))))))

(t/deftest a-failing-op-still-terminates
  (let [{:keys [status ex]} (request {:op "sayid-trace-ns" :action "bogus"
                                      :ns "sayid.test-ns1"})]
    (t/is (contains? status "error"))
    (t/is (contains? status "done"))
    (t/is (string? ex))))
