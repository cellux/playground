(ns omkamra.dev.on-demand-http-test
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dev.on-demand-http :as http]
            [omkamra.dev.on-demand-http.core :as core]))

(deftest server-configuration-is-discoverable
  (is (= {:host "127.0.0.1" :port 8080}
         (http/server-config))))

(deftest handler-resolution-describes-the-selected-var
  (let [descriptor (http/resolve-handler "/rb/explores/dev/http/hello")]
    (testing "direct handler resolution"
      (is (= {:uri "/rb/explores/dev/http/hello"
              :namespace 'rb.explores.dev.http
              :var 'hello
              :resolution :direct}
             (select-keys descriptor [:uri :namespace :var :resolution]))))
    (is (var? (:handler-var descriptor)))))

(deftest handler-resolution-supports-index-fallback
  (let [descriptor (http/resolve-handler "/rb/explores/dev/http")]
    (is (= {:namespace 'rb.explores.dev.http
            :var 'index
            :resolution :index}
           (select-keys descriptor [:namespace :var :resolution])))))

;; ---------------------------------------------------------------------------
;; Informative failures
;; ---------------------------------------------------------------------------

(defn- throwing-handler
  [_request]
  (throw (RuntimeException. "kaboom")))

(defn- overflow-handler
  [_request]
  (throw (StackOverflowError. "too deep")))

(defn- compiler-error-handler
  [_request]
  (throw (clojure.lang.Compiler$CompilerException.
          "src/demo/broken.clj" 12 4 (RuntimeException. "inner boom"))))

(defn- resolved-handler
  [handler-var]
  (fn [uri]
    {:uri uri
     :namespace 'test.handler
     :var 'handler
     :handler-var handler-var
     :resolution :direct}))

(defn- body-of
  [handler-var]
  (with-redefs [core/resolve-handler (resolved-handler handler-var)]
    (:body (#'core/handler :compiler {:uri "/test/failure"}))))

(deftest throwing-handler-returns-informative-500
  (with-redefs [core/resolve-handler (resolved-handler #'throwing-handler)]
    (let [response (#'core/handler :compiler {:uri "/test/failure"})]
      (is (= 500 (:status response)))
      (is (= "text/plain; charset=utf-8"
             (get-in response [:headers "content-type"])))
      (is (= "no-store" (get-in response [:headers "cache-control"])))
      (is (re-find #"/test/failure" (:body response)))
      (is (re-find #"RuntimeException" (:body response)))
      (is (re-find #"kaboom" (:body response))))))

(deftest stack-overflow-error-is-described-not-empty
  (let [body (body-of #'overflow-handler)]
    (is (re-find #"StackOverflowError" body))
    (is (re-find #"too deep" body))))

(deftest compiler-exception-keeps-location-and-root-cause
  (let [body (body-of #'compiler-error-handler)]
    (is (re-find #"src/demo/broken.clj:12" body))
    (is (re-find #"CompilerException" body))
    (is (re-find #"inner boom" body))))

(deftest failing-resolution-is-reported
  (with-redefs [core/resolve-handler
                (fn [_] (throw (ex-info "cannot resolve"
                                        {:file "resolver.clj" :line 7})))]
    (let [response (#'core/handler :compiler {:uri "/test/failure"})]
      (is (= 500 (:status response)))
      (is (re-find #"cannot resolve" (:body response)))
      (is (re-find #"resolver.clj:7" (:body response))))))

(deftest fatal-errors-are-rethrown-not-swallowed
  (is (thrown? OutOfMemoryError
               (with-redefs [core/resolve-handler
                             (fn [_] (throw (OutOfMemoryError. "oom")))]
                 (#'core/handler :compiler {:uri "/test/failure"}))))
  (is (thrown? ThreadDeath
               (with-redefs [core/resolve-handler
                             (fn [_] (throw (ThreadDeath.)))]
                 (#'core/handler :compiler {:uri "/test/failure"})))))

(deftest resolve-handler-still-throws-compilation-errors
  (with-redefs [require
                (fn [& _]
                  (throw (clojure.lang.Compiler$CompilerException.
                          "src/demo/broken.clj" 3 1 (RuntimeException. "unresolved"))))]
    (is (thrown? clojure.lang.Compiler$CompilerException
                 (core/resolve-handler "/test/broken")))))
