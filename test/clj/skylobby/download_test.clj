(ns skylobby.download-test
  (:require
    [clj-http.client :as clj-http]
    [clojure.java.io :as io]
    [clojure.test :refer [deftest is testing]]
    [skylobby.download :as download]))


(set! *warn-on-reflection* true)


(def sha "e47ed691d42e9981926020eb523c5c257b1b9ee83a6b29a1702cef9f05332d81")

(defn lookup-response [body]
  (fn [url {:keys [form-params]}]
    (is (= "https://hub.coilbox.org/api/v1/maps/lookup" url))
    (is (= {:names ["Comet Catcher Redux v3.1"]} form-params))
    {:body body}))

(deftest search-coilbox-hub
  (testing "keeps direct downloads in the hub's order"
    (with-redefs [clj-http/post (lookup-response
                                  {:format "coilbox-hub-map-lookup"
                                   :version 1
                                   :results [{:map_name "Comet Catcher Redux v3.1"
                                              :map {:downloads [{:kind "github" :value "someone/maps"}
                                                                {:kind "url" :value "https://a.example/maps/ccr.sd7" :filename "ccr.sd7" :sha256 sha}
                                                                {:kind "url" :value "http://b.example/maps/ccr.sd7" :filename "ccr.sd7"}
                                                                {:kind "url" :value "https://c.example/maps/ccr.sd7" :filename "../ccr.sd7"}
                                                                {:kind "url" :value "https://d.example/maps/ccr.zip" :filename "ccr.zip"}
                                                                {:kind "url" :value "https://e.example/maps/ccr.sd7" :filename "ccr.sd7" :sha256 "nothex"}]}}]})]
      (is (= {:downloads [{:url "https://a.example/maps/ccr.sd7" :filename "ccr.sd7" :sha256 sha}
                          {:url "https://e.example/maps/ccr.sd7" :filename "ccr.sd7"}]}
             (download/search-coilbox-hub {:springname "Comet Catcher Redux v3.1"})))))
  (testing "nil when the hub does not know the map"
    (with-redefs [clj-http/post (lookup-response
                                  {:version 1
                                   :results [{:map_name "Comet Catcher Redux v3.1" :map nil}]})]
      (is (nil? (download/search-coilbox-hub {:springname "Comet Catcher Redux v3.1"})))))
  (testing "nil when the hub knows the map but has no usable download"
    (with-redefs [clj-http/post (lookup-response
                                  {:version 1
                                   :results [{:map_name "Comet Catcher Redux v3.1"
                                              :map {:downloads [{:kind "github" :value "someone/maps"}]}}]})]
      (is (nil? (download/search-coilbox-hub {:springname "Comet Catcher Redux v3.1"})))))
  (testing "error for a lookup version this does not understand"
    (with-redefs [clj-http/post (lookup-response {:version 2 :results []})]
      (is (= {:error "Unsupported Coilbox Hub map lookup version 2"}
             (download/search-coilbox-hub {:springname "Comet Catcher Redux v3.1"})))))
  (testing "error when the hub cannot be reached"
    (with-redefs [clj-http/post (fn [& _] (throw (ex-info "connect timed out" {})))]
      (is (= {:error "connect timed out"}
             (download/search-coilbox-hub {:springname "Comet Catcher Redux v3.1"}))))))

(deftest file-sha256
  (let [file (java.io.File/createTempFile "skylobby-sha256" ".txt")]
    (try
      (spit file "abc")
      (is (= "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
             (download/file-sha256 file)))
      (finally
        (io/delete-file file true)))))
