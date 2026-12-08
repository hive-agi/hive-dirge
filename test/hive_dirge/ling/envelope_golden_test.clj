(ns hive-dirge.ling.envelope-golden-test
  "Golden pin of every JSON-RPC frame hive-dirge.ling.domain builds for the
  ACP client, the method-not-found code it answers with, and the stop reason
  a session/prompt result folds to."
  (:require [clojure.test :refer [deftest is]]
            [hive-dirge.ling.domain :as d]
            [hive-test.golden :as golden]))

;; SPDX-License-Identifier: MIT

(defn- frames []
  {:request          (d/request 1 "x/y" {"a" 1})
   :request-nil      (d/request 2 "x/y" nil)
   :notification     (d/notification "x/n" {"a" 1})
   :notification-nil (d/notification "x/n" nil)
   :result           (d/result-response 3 {"ok" true})
   :result-nil       (d/result-response "s-4" nil)
   :error            (d/error-response 5 d/method-not-found "client does not handle fs/read_text_file")
   :initialize       (d/initialize-request 0)
   :session-new      (d/new-session-request 1 "/work" [{"name" "m"}])
   :session-prompt   (d/prompt-request 2 "sid" "hi")
   :session-cancel   (d/cancel-notification "sid")
   :method-not-found d/method-not-found
   :protocol-version d/protocol-version})

(defn- stop-reasons []
  (into (sorted-map)
        (map (fn [[k result]] [k (:stop-reason (d/prompt-result->event "sid" result))]))
        {:nil-result    nil
         :no-reason     {}
         :blank         {"stopReason" " "}
         :not-a-map     "end_turn"
         :end-turn      {"stopReason" "end_turn"}
         :max-tokens    {"stopReason" "max_tokens"}
         :max-turns     {"stopReason" "max_turn_requests"}
         :refusal       {"stopReason" "refusal"}
         :cancelled     {"stopReason" "cancelled"}
         :unknown       {"stopReason" "something_else"}}))

(golden/deftest-golden acp-frames-golden
  "test/golden/ling-acp-frames.edn"
  {:frames       (frames)
   :stop-reasons (stop-reasons)})

(deftest frames-are-string-keyed
  (is (every? string? (mapcat keys (vals (dissoc (frames) :method-not-found :protocol-version))))))
