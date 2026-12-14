(ns hive-dirge.root-tool-contract-test
  (:require [hive-addon.tool-contract.test :refer [deftest-root-tools]]
            [hive-addon.protocol :as proto]
            [hive-dirge.economy.addon :as economy]
            [hive-dirge.probe.addon :as probe]
            [hive-dirge.hive.addon :as hive]))

(deftest-root-tools economy-root-tools
  (proto/tools (economy/addon-ctor {})))

(deftest-root-tools probe-root-tools
  (proto/tools (probe/addon-ctor {})))

;; hive.dirge advertises its tools only inside dirge (they proxy dirge's own
;; MCP connection), so on the JVM `proto/tools` is intentionally empty. The
;; contract is checked on the tool defs as data, independent of the runtime.
(deftest-root-tools hive-root-tools
  (hive/tool-defs hive/harness-ports (constantly {})))

;; The JVM-visible surface: no tools advertised, so nothing to check.
(deftest-root-tools hive-root-tools-outside-dirge
  (proto/tools (hive/addon-ctor {}))
  :allow-empty? true)
