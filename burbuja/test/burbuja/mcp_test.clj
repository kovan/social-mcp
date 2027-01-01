(ns burbuja.mcp-test
  (:require [burbuja.mcp]
            [clojure.test :refer [deftest is testing]]))

(deftest tool-call-validates-required-arguments-before-dispatch
  (testing "a missing post URL returns a concise tool error without reaching curl"
    (let [response (#'burbuja.mcp/handle-tools-call
                    1
                    {:name "reply_comment"
                     :arguments {:message "Reply text"}})
          result (:result response)
          error-text (get-in result [:content 0 :text])]
      (is (true? (:isError result)))
      (is (= "Error: Missing required argument for reply_comment: post_url"
             error-text))
      (is (not (re-find #"NullPointerException|ProcessBuilder" error-text)))))

  (testing "blank required values are rejected as missing"
    (let [response (#'burbuja.mcp/handle-tools-call
                    2
                    {:name "reply_comment"
                     :arguments {:post_url "  " :message ""}})
          error-text (get-in response [:result :content 0 :text])]
      (is (= "Error: Missing required arguments for reply_comment: post_url, message"
             error-text)))))

(deftest report-post-requires-a-reason
  (let [response (#'burbuja.mcp/handle-tools-call
                  3
                  {:name "report_post"
                   :arguments {:post_url "https://www.burbuja.info/inmobiliaria/posts/1/"}})]
    (is (= "Error: Missing required argument for report_post: reason"
           (get-in response [:result :content 0 :text])))))

(deftest drop-excluded-hides-listed-threads
  (let [f (java.io.File/createTempFile "cobertura" ".txt")
        listing (str "# Trending threads (3)\n\n"
                     "1. Uno\n   https://www.burbuja.info/inmobiliaria/temas/uno.100/\n"
                     "2. Dos\n   https://www.burbuja.info/inmobiliaria/temas/dos.200/\n   resumen\n\n"
                     "## Otra seccion (1)\n\n"
                     "3. Tres\n   https://www.burbuja.info/inmobiliaria/temas/tres.300/\n")]
    (spit f "200\tsaltado:x\t-\nalerta-300\tcomentado\t-\n")
    (let [out (#'burbuja.mcp/drop-excluded listing (str (.getPath f) ",/no/such/file"))]
      (testing "threads whose ID starts a line of the file are dropped with their lines"
        (is (not (re-find #"Dos|resumen|dos\.200" out))))
      (testing "other items, headers and alert lines keyed by post ID are untouched"
        (is (re-find #"uno\.100" out))
        (is (re-find #"tres\.300" out))
        (is (re-find #"## Otra seccion" out)))
      (testing "the footer says how many were hidden"
        (is (re-find #"\(1 threads already listed" out))))
    (testing "without a file the listing is returned as is"
      (is (= listing (#'burbuja.mcp/drop-excluded listing nil))))
    (.delete f)))

(deftest drop-excluded-expands-globs
  (let [dir (doto (java.io.File/createTempFile "cob" "") .delete .mkdir)
        listing "1. Uno\n   https://www.burbuja.info/inmobiliaria/temas/uno.100/\n2. Dos\n   https://www.burbuja.info/inmobiliaria/temas/dos.200/\n"]
    (spit (java.io.File. dir "cobertura-a.txt") "100\tx\t-\n")
    (spit (java.io.File. dir "cobertura-b.txt") "200\tx\t-\n")
    (spit (java.io.File. dir "otro.txt") "999\tx\t-\n")
    (let [out (#'burbuja.mcp/drop-excluded listing (str (.getPath dir) "/cobertura-*.txt"))]
      (is (not (re-find #"uno\.100|dos\.200" out)))
      (is (re-find #"\(2 threads already listed" out)))
    (doseq [f (.listFiles dir)] (.delete f))
    (.delete dir)))
