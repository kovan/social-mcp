(ns twitter.read
  "Read X by loading its pages in the real browser and looking at the DOM."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [twitter.cdp :as cdp])
  (:import [java.net URLEncoder]))

(def ^:private base-url "https://x.com")
(def ^:private dom-js (delay (slurp (io/resource "twitter/dom.js"))))

(def ^:private logged-out-message
  (str "Not logged in to x.com: X rejected the session cookies. "
       "Log in to x.com in Chrome again and retry."))

(defn js [conn expression]
  (cdp/eval! conn (str "(() => {" @dom-js "\nreturn " expression ";\n})()")))

(defn- wait-js [conn expression timeout-ms]
  (cdp/wait-until! conn (str "(() => {" @dom-js "\nreturn " expression ";\n})()") timeout-ms))

(defn- with-page [f]
  (let [conn (cdp/open-page!)]
    (try
      (cdp/init-page! conn)
      (f conn)
      (finally (cdp/close! conn)))))

(defn goto! [conn path]
  (cdp/call! conn "Page.navigate" {:url (str base-url path)})
  (Thread/sleep 1000))

(defn- require-session! [conn]
  (case (wait-js conn "session()" 20000)
    "in" true
    "out" (throw (ex-info logged-out-message {}))
    (throw (ex-info "X did not finish loading" {:url (cdp/eval! conn "location.href")}))))

(defn- show-originals!
  "Undo X's automatic translations. The button is rendered before the page
   reacts to clicks, so keep clicking until none is left."
  [conn]
  (loop [tries 12]
    (when (and (pos? tries) (pos? (or (js conn "showOriginals()") 0)))
      (Thread/sleep 500)
      (recur (dec tries)))))

(defn collect!
  "Run the reader repeatedly while scrolling, since X only keeps visible items
   in the DOM. Stops at n items or after three scrolls with nothing new."
  [conn reader n]
  (wait-js conn (str reader ".length > 0") 15000)
  (loop [seen {} order [] idle 0]
    (show-originals! conn)
    (let [fresh (remove #(contains? seen (:id %)) (js conn reader))
          seen (into seen (map (juxt :id identity)) fresh)
          order (into order (distinct (map :id fresh)))
          idle (if (seq fresh) 0 (inc idle))]
      (if (or (>= (count order) n) (>= idle 3))
        (mapv seen (take n order))
        (do (cdp/eval! conn "window.scrollBy(0, window.innerHeight * 0.8)")
            (Thread/sleep 1000)
            (recur seen order idle))))))

(defn- read-page [path reader n]
  (with-page
    (fn [conn]
      (goto! conn path)
      (require-session! conn)
      (collect! conn reader n))))

(defn- encode [s] (URLEncoder/encode (str s) "UTF-8"))

(defn search [query n & {:keys [sort]}]
  (read-page (str "/search?q=" (encode query) "&src=typed_query"
                  (when (= "latest" (str/lower-case (or sort ""))) "&f=live"))
             "readTweets()" n))

(defn timeline [n]
  (read-page "/home" "readTweets()" n))

(defn trending []
  (read-page "/explore/tabs/trending" "readTrends()" 30))

(defn notifications
  "Replies and mentions addressed to the logged-in account, newest first.
   X's notifications page kept serving a stale list, so this searches
   `(to:me OR @me) -from:me` in Latest instead; likes and follows are not
   included."
  [n]
  (with-page
    (fn [conn]
      (goto! conn "/home")
      (require-session! conn)
      (let [me (or (wait-js conn "myHandle()" 15000)
                   (throw (ex-info "Could not find the logged-in account's handle" {})))
            q (str "(to:" me " OR @" me ") -from:" me)]
        (goto! conn (str "/search?q=" (encode q) "&src=typed_query&f=live"))
        (require-session! conn)
        (collect! conn "readTweets()" n)))))

(defn thread
  "Works without a session too, but X then shows only a few replies."
  [tweet-id]
  (when-not (re-matches #"\d+" (str tweet-id))
    (throw (ex-info "tweet_id must be numeric" {:tweet-id tweet-id})))
  (with-page
    (fn [conn]
      (goto! conn (str "/i/status/" tweet-id))
      (let [tweets (collect! conn "readTweets()" 40)]
        {:tweets tweets
         :partial? (not= "in" (js conn "session()"))}))))

(defn follow-user [screen-name]
  (let [sn (str/replace (str screen-name) #"^@" "")]
    (when-not (re-matches #"\w{1,15}" sn)
      (throw (ex-info "Invalid screen name" {:screen-name screen-name})))
    (with-page
      (fn [conn]
        (goto! conn (str "/" sn))
        (require-session! conn)
        (case (wait-js conn "followState()" 15000)
          "following" (str "Already following @" sn)
          "not-following"
          (do (js conn "(followButton().click(), true)")
              (if (wait-js conn "followState() === 'following'" 10000)
                (str "Now following @" sn)
                (throw (ex-info (str "Follow of @" sn " was not confirmed by the page") {}))))
          (throw (ex-info (str "No Follow button found for @" sn) {})))))))
