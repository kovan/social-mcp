(ns burbuja.media-test
  (:require [burbuja.forum]
            [burbuja.media]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]])
  (:import [org.jsoup Jsoup]))

(defn- parse-post [body & [after]]
  (:content (#'burbuja.forum/parse-post
             (.selectFirst (Jsoup/parseBodyFragment
                            (str "<article class=\"message--post\"><div class=\"bbWrapper\">"
                                 body "</div>" after "</article>"))
                           "article"))))

(deftest posts-list-their-images
  (is (= "Mira [image: https://i.imgur.com/a.png?x=1&y=2] esto"
         (str/replace (parse-post "Mira<img class=\"bbImage\" src=\"https://i.imgur.com/a.png?x=1&amp;y=2\" data-url=\"\">esto")
                      #" +" " ")))
  (testing "the original address is used instead of the forum's proxy"
    (is (= "[image: http://example.com/a.gif]"
           (parse-post "<img class=\"bbImage\" src=\"/inmobiliaria/proxy.php?image=x\" data-url=\"http://example.com/a.gif\">"))))
  (testing "an attachment thumbnail gives the full image, once"
    (is (= "[image: https://www.burbuja.info/inmobiliaria/attachments/a-jpg.1/]"
           (parse-post "<a href=\"/inmobiliaria/attachments/a-jpg.1/\"><img class=\"bbImage\" src=\"/data/thumb.jpg\"></a>"))))
  (testing "smilies and link preview images are not listed"
    (is (= "Hola" (parse-post "Hola<img class=\"smilie\" src=\"/s.png\"><img class=\"bbCodeBlockUnfurl-image\" src=\"https://e.com/i.jpg\">"))))
  (testing "attachments outside the text are listed"
    (is (= "Hola\n[video: https://www.burbuja.info/inmobiliaria/attachments/v-mp4.2/]"
           (parse-post "Hola" "<section class=\"message-attachments\"><a href=\"/inmobiliaria/attachments/v-mp4.2/\">v</a></section>")))))

(deftest posts-list-their-embeds
  (is (= "[video: https://www.youtube.com/watch?v=-OcLz_WY0Ls]"
         (parse-post "<div data-media-site-id=\"youtube\" data-media-key=\"-OcLz_WY0Ls\"><div><iframe src=\"https://www.youtube.com/embed/-OcLz_WY0Ls?list=x\"></iframe></div></div>")))
  (is (= "[tweet: https://twitter.com/x/status/123]"
         (parse-post "<div data-media-site-id=\"twitter\" data-media-key=\"123\"><a href=\"https://twitter.com/x/status/123\"><i></i></a></div>")))
  (is (= "[video: https://rumble.com/embed/v1/]"
         (parse-post "<div data-media-site-id=\"rumble\" data-media-key=\"v1\"><iframe src=\"https://rumble.com/embed/v1/\"></iframe></div>"))))

(deftest only-public-http-urls-are-fetched
  (doseq [url ["file:///etc/passwd" "ftp://example.com/a" "" nil
               "http://127.0.0.1/a.png" "http://localhost:8080/" "http://192.168.1.1/"
               "http://169.254.169.254/latest/meta-data" "http://[::1]/" "http://100.64.0.1/"
               "http://burbuja.info@127.0.0.1/"]]
    (is (thrown? clojure.lang.ExceptionInfo (#'burbuja.media/check-url! url)) (str url)))
  (is (#'burbuja.media/burbuja-url? "https://www.burbuja.info/inmobiliaria/attachments/a.1/"))
  (is (not (#'burbuja.media/burbuja-url? "https://burbuja.info.evil.com/a")))
  (is (not (#'burbuja.media/burbuja-url? "https://notburbuja.info/a"))))

(deftest playlists-are-not-accepted-as-media
  (let [f (java.io.File/createTempFile "kind" "")]
    (doseq [[content expected] {"#EXTM3U\nfile:///etc/passwd" nil
                                "ffconcat version 1.0\n" nil
                                "<!DOCTYPE html>" nil
                                "" nil
                                "GIF89a..........." "image/gif"
                                "RIFF0000WEBPVP8 " "image/webp"
                                "0000ftypisom0000" :video}]
      (spit f content)
      (is (= expected (#'burbuja.media/file-kind f)) content))
    (.delete f)))

(deftest scrolling-captions-are-not-repeated
  (is (= [[1.0 "hola a todos"] [3.5 "qué tal > bien"]]
         (#'burbuja.media/parse-vtt
          (str "WEBVTT\nKind: captions\n\n"
               "00:00:01.000 --> 00:00:03.000 align:start\n \nhola<00:00:01.500><c> a todos</c>\n\n"
               "00:00:03.000 --> 00:00:03.500\nhola a todos\n \n\n"
               "00:00:03.500 --> 00:00:05.000\nhola a todos\nqué tal &gt; bien\n")))))

(deftest subtitles-prefer-written-then-original-language
  (let [choose #'burbuja.media/choose-subtitles]
    (is (= ["es-419" false] (choose {:language "es" :subtitles {:en [] :es-419 []}
                                     :automatic_captions {:es-orig []}})))
    (is (= ["de-orig" true] (choose {:language "de" :subtitles {:live_chat []}
                                     :automatic_captions {:es [] :de-orig [] :en []}})))
    (is (nil? (choose {:subtitles {} :automatic_captions {}})))))

(deftest times-accept-seconds-and-clock-notation
  (is (= [nil 95.0 95.0 95.0 3695.5]
         (map #'burbuja.media/parse-clock [nil 95 "95" "1:35" "1:01:35.5"])))
  (is (thrown? clojure.lang.ExceptionInfo (#'burbuja.media/parse-clock "pronto"))))
