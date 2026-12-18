(ns skylobby.auto-resources-test
  (:require
    [clojure.test :refer [deftest is testing]]
    [skylobby.auto-resources :as auto-resources]
    [skylobby.fs :as fs]
    [skylobby.resource :as resource]))


(set! *warn-on-reflection* true)


(def map-name "Comet Catcher Redux v3.1")

(def hub-result
  {:downloads [{:url "https://a.example/maps/ccr.sd7" :filename "ccr.sd7"}]})

(defn map-task-types [state]
  (with-redefs [fs/file-exists? (constantly false)]
    (->> (auto-resources/auto-resources-tasks
           {:map-name map-name
            :spring-root (fs/file (System/getProperty "java.io.tmpdir") "skylobby-auto-resources-test")}
           state)
         (map :spring-lobby/task-type)
         (filter #{:spring-lobby/search-springfiles
                   :spring-lobby/download-springfiles
                   :spring-lobby/search-coilbox-hub
                   :spring-lobby/download-coilbox-hub})
         set)))

(deftest coilbox-hub-after-springfiles
  (testing "springfiles is searched first"
    (is (= #{:spring-lobby/search-springfiles}
           (map-task-types {}))))
  (testing "springfiles download wins while it has tries left"
    (is (= #{:spring-lobby/download-springfiles}
           (map-task-types {:springfiles-search-results {map-name {:filename "ccr.sd7"
                                                                    :mirrors ["https://sf.example/ccr.sd7"]}}}))))
  (testing "hub is not searched while springfiles is still searching"
    (is (= #{}
           (map-task-types {:springfiles-search-results {map-name nil}
                            :tasks-by-kind {:spring-lobby/other-task #{{:spring-lobby/task-type :spring-lobby/search-springfiles
                                                                         :springname map-name}}}}))))
  (testing "hub is searched once springfiles has no map"
    (is (= #{:spring-lobby/search-coilbox-hub}
           (map-task-types {:springfiles-search-results {map-name nil}}))))
  (testing "hub is searched once the springfiles mirror is out of tries"
    (is (= #{:spring-lobby/search-coilbox-hub}
           (map-task-types {:springfiles-search-results {map-name {:filename "ccr.sd7"
                                                                    :mirrors ["https://sf.example/ccr.sd7"]}}
                            :http-download {"https://sf.example/ccr.sd7" {:tries resource/max-tries}}}))))
  (testing "hub download follows a hub search that found the map"
    (is (= #{:spring-lobby/download-coilbox-hub}
           (map-task-types {:springfiles-search-results {map-name nil}
                            :coilbox-hub-search-results {map-name hub-result}}))))
  (testing "nothing more once hub downloads are out of tries or the hub failed"
    (is (= #{}
           (map-task-types {:springfiles-search-results {map-name nil}
                            :coilbox-hub-search-results {map-name hub-result}
                            :http-download {"https://a.example/maps/ccr.sd7" {:tries resource/max-tries}}})))
    (is (= #{}
           (map-task-types {:springfiles-search-results {map-name nil}
                            :coilbox-hub-search-results {map-name {:error "timed out"}}})))))
