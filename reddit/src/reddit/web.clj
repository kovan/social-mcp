(ns reddit.web
  "Authenticated web interactions with Reddit (comment, submit, vote)."
  (:require [clojure.string :as str]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [reddit.cookies :as cookies]
            [reddit.oauth :as oauth])
  (:import [java.net URLEncoder]))

(def ^:private ua
  ;; Reddit blocks curl requests that claim to be a browser; a
  ;; <platform>:<app>:<version> UA is what it asks scripts to send.
  (or (not-empty (System/getenv "REDDIT_USER_AGENT"))
      "linux:social-mcp:0.1.0 (by /u/one_user)"))

(def ^:private cookie-jar (atom nil))
(def ^:private modhash (atom nil))

(defn- init-cookies! []
  (let [cks (cookies/get-cookies ".reddit.com")
        f (java.io.File/createTempFile "reddit-cookies" ".txt")]
    (.deleteOnExit f)
    (with-open [w (io/writer f)]
      (.write w "# Netscape HTTP Cookie File\n")
      (doseq [{:keys [name value path host]} cks]
        (when (and (seq value) (some? host))
          (.write w (str host "\t"
                         (if (str/starts-with? host ".") "TRUE" "FALSE") "\t"
                         path "\t"
                         "TRUE\t"
                         "0\t"
                         name "\t"
                         value "\n")))))
    (reset! cookie-jar (.getAbsolutePath f))
    (binding [*out* *err*]
      (println (str "Loaded " (count cks) " cookies for reddit.com")))))

(defn- fetch-modhash! []
  (when-not @modhash
    (init-cookies!)
    (let [pb (ProcessBuilder. ["curl" "-sSL"
                                "-b" @cookie-jar "-c" @cookie-jar
                                "-H" (str "User-Agent: " ua)
                                "https://old.reddit.com/api/me.json"])
          proc (.start pb)
          out (str/trim (slurp (.getInputStream proc)))
          _ (.waitFor proc)
          data (when (seq out) (json/read-str out :key-fn keyword))
          mh (get-in data [:data :modhash])]
      (if (seq mh)
        (do (reset! modhash mh)
            (binding [*out* *err*]
              (println "Got modhash for" (get-in data [:data :name]))))
        (throw (ex-info "Could not get modhash - make sure you're logged in to Reddit in Chrome" {}))))))

(defn- cookie-api-post [endpoint params]
  (init-cookies!)
  (fetch-modhash!)
  (let [body-file (java.io.File/createTempFile "reddit-resp" ".json")
        form-data (str/join "&"
                    (map (fn [[k v]]
                           (str (URLEncoder/encode (name k) "UTF-8") "="
                                (URLEncoder/encode (str v) "UTF-8")))
                         (assoc params :uh @modhash :api_type "json")))
        args ["curl" "-sSL"
              "-b" @cookie-jar "-c" @cookie-jar
              "-H" (str "User-Agent: " ua)
              "-X" "POST"
              "-d" form-data
              "-o" (.getAbsolutePath body-file)
              "-w" "%{http_code}"
              (str "https://old.reddit.com/api/" endpoint)]
        pb (ProcessBuilder. ^java.util.List args)
        proc (.start pb)
        status-str (str/trim (slurp (.getInputStream proc)))
        err (str/trim (slurp (.getErrorStream proc)))
        exit (.waitFor proc)
        body (slurp body-file)]
    (.delete body-file)
    (when-not (zero? exit)
      (binding [*out* *err*]
        (println "curl error:" err)))
    {:status (or (parse-long status-str) 0)
     :body body
     :data (try (json/read-str body :key-fn keyword) (catch Exception _ nil))}))

(defn- cookie-api-get
  "Authenticated GET request to old.reddit.com."
  [url]
  (init-cookies!)
  (let [pb (ProcessBuilder. ["curl" "-sSL"
                              "-b" @cookie-jar "-c" @cookie-jar
                              "-H" (str "User-Agent: " ua)
                              url])
        proc (.start pb)
        out (str/trim (slurp (.getInputStream proc)))
        _ (.waitFor proc)]
    (when (seq out)
      (if (str/starts-with? out "<")
        ;; Reddit served an HTML page instead of JSON; surface what it says
        (let [title (second (re-find #"(?is)<title[^>]*>(.*?)</title>" out))
              text (-> out
                       (str/replace #"(?is)<(script|style)[^>]*>.*?</\1>" " ")
                       (str/replace #"<[^>]*>" " ")
                       (str/replace #"\s+" " ")
                       str/trim)]
          (throw (ex-info (str "Reddit returned HTML instead of JSON. Title: "
                               (some-> title str/trim)
                               " | Text: " (subs text 0 (min 800 (count text))))
                          {:url url})))
        (json/read-str out :key-fn keyword)))))

(defn- api-post
  "POST to /api/<endpoint>, via OAuth when configured, else Chrome cookies."
  [endpoint params]
  (if (oauth/enabled?)
    (oauth/request :post (str "/api/" endpoint) (assoc params :api_type "json"))
    (cookie-api-post endpoint params)))

(defn- api-get
  "Authenticated GET, via OAuth when configured, else Chrome cookies."
  [url]
  (if (oauth/enabled?)
    (:data (oauth/request :get url))
    (cookie-api-get url)))

(defn- with-footer
  "Append REDDIT_FOOTER (e.g. an AI disclosure) to text the bot publishes."
  [text]
  (if-let [footer (not-empty (System/getenv "REDDIT_FOOTER"))]
    (str text "\n\n" footer)
    text))

(defn- relative-time [epoch-secs]
  (when epoch-secs
    (let [now (quot (System/currentTimeMillis) 1000)
          diff (- now (long epoch-secs))]
      (cond
        (< diff 60) "just now"
        (< diff 3600) (str (quot diff 60) "m ago")
        (< diff 86400) (str (quot diff 3600) "h ago")
        :else (str (quot diff 86400) "d ago")))))

(defn- format-inbox-item
  [{:keys [kind data]}]
  (let [{:keys [author subject body created_utc context
                subreddit link_title new]} data
        kind-label (case kind "t1" "comment reply" "t4" "message" kind)
        time-str (relative-time created_utc)
        link (when (seq context)
               (str "https://old.reddit.com" context))]
    (str (when new "**[NEW]** ")
         "**" (or author "[deleted]") "** (" kind-label ")"
         (when time-str (str " - " time-str)) "\n"
         (when (and (seq subreddit) (seq link_title))
           (str "r/" subreddit " | " link_title "\n"))
         (when (and (= kind "t4") (seq subject))
           (str "Subject: " subject "\n"))
         (when (seq body) (str body "\n"))
         (when link (str link "\n")))))

(defn inbox
  "Fetch the authenticated user's inbox. Returns formatted markdown."
  [n]
  (let [limit (min (max n 1) 100)
        url (str "https://old.reddit.com/message/inbox/.json?limit=" limit "&raw_json=1")
        response (api-get url)
        items (get-in response [:data :children])]
    (if (seq items)
      (str "# Inbox (" (count items) " items)\n\n"
           (str/join "\n---\n\n"
             (map-indexed
               (fn [i item]
                 (str (inc i) ". " (format-inbox-item item)))
               items)))
      "# Inbox\n\nNo messages.")))

(defn reply-comment
  "Reply to a comment or post on Reddit. thing-id is the fullname (t1_ or t3_ prefixed)."
  [thing-id message]
  (let [resp (api-post "comment" {:thing_id thing-id :text (with-footer message)})
        errors (get-in resp [:data :json :errors])]
    (if (and (seq errors) (not= errors []))
      (throw (ex-info (str "Reddit API error: " (pr-str errors)) {:errors errors}))
      (str "Reply posted successfully to " thing-id "."))))

(defn list-flairs
  "List available post flairs for a subreddit."
  [subreddit]
  (let [url (str "https://old.reddit.com/r/" subreddit "/api/link_flair_v2.json")
        flairs (api-get url)]
    (if (seq flairs)
      (str "# Flairs for r/" subreddit " (" (count flairs) ")\n\n"
           (clojure.string/join "\n"
             (map (fn [{:keys [id text]}]
                    (str "- " text " [" id "]"))
                  flairs)))
      (str "# Flairs for r/" subreddit "\n\nNo flairs found (or sub doesn't require them)."))))

(defn mark-inbox-read
  "Mark inbox messages as read. Pass specific fullnames (e.g. t1_abc,t4_def)
   or nil/empty to mark everything as read."
  [ids]
  (if (seq ids)
    (do (api-post "read_message" {:id ids})
        (str "Marked as read: " ids))
    (do (api-post "read_all_messages" {})
        "Marked all inbox messages as read.")))

(defn my-comments
  "Fetch the current user's recent comments."
  [n]
  (let [limit (min (max n 1) 100)
        url (str "https://old.reddit.com/user/" (or (oauth/username) "me")
                 "/comments.json?limit=" limit "&raw_json=1")
        response (api-get url)
        items (get-in response [:data :children])]
    (if (seq items)
      (str "# My recent comments (" (count items) ")\n\n"
           (str/join "\n---\n\n"
             (map-indexed
               (fn [i {:keys [data]}]
                 (let [{:keys [body subreddit link_title permalink
                               created_utc score name]} data]
                   (str (inc i) ". **r/" subreddit "** | " link_title "\n"
                        (relative-time created_utc) " | " score " pts | [" name "]\n"
                        "https://www.reddit.com" permalink "\n"
                        (when (seq body)
                          (str (subs body 0 (min 300 (count body)))
                               (when (> (count body) 300) "..."))))))
               items)))
      "# My recent comments\n\nNo comments found.")))

(defn read-thread
  "Fetch a thread using authenticated access. Returns raw API data."
  [subreddit post-id]
  (let [url (str "https://old.reddit.com/r/" subreddit "/comments/" post-id ".json?raw_json=1")]
    (api-get url)))

(defn submit-post
  "Submit a new post to a subreddit. kind is 'self' or 'link'."
  [subreddit title kind & {:keys [text url flair-id]}]
  (let [params (cond-> {:sr subreddit :title title :kind kind}
                 (= kind "self") (assoc :text (with-footer (or text "")))
                 url (assoc :url url)
                 flair-id (assoc :flair_id flair-id))
        resp (api-post "submit" params)
        errors (get-in resp [:data :json :errors])]
    (if (and (seq errors) (not= errors []))
      (throw (ex-info (str "Reddit API error: " (pr-str errors)) {:errors errors}))
      (let [post-url (get-in resp [:data :json :data :url])]
        (str "Post submitted successfully."
             (when post-url (str " URL: " post-url)))))))

(defn subscribe
  "Subscribe to (or unsubscribe from) one or more subreddits.
   names: comma-separated subreddit names without r/."
  [names unsubscribe?]
  (let [names (->> (str/split (str names) #"[,\s]+") (remove str/blank?) (str/join ","))]
    (when (str/blank? names) (throw (ex-info "No subreddit names given" {})))
    (api-post "subscribe" {:action (if unsubscribe? "unsub" "sub") :sr_name names})
    (str (if unsubscribe? "Unsubscribed from: " "Subscribed to: ") names)))

(defn subreddit-info
  "Basic facts about a subreddit: subscribers, age, last post, whether you're subscribed."
  [subreddit]
  (let [about (api-get (str "https://www.reddit.com/r/" subreddit "/about.json"))
        a (or (:data about) about)
        newest (api-get (str "https://www.reddit.com/r/" subreddit "/new.json?limit=1"))
        post (-> (or (:data newest) newest) :children first :data)]
    (str "r/" (:display_name a) "\n"
         "Title: " (:title a) "\n"
         "Subscribers: " (:subscribers a) "\n"
         "Type: " (:subreddit_type a) (when (:over18 a) " (NSFW)") "\n"
         "Created: " (relative-time (:created_utc a)) "\n"
         "Newest post: " (if post (relative-time (:created_utc post)) "none") "\n"
         "You are subscribed: " (boolean (:user_is_subscriber a)) "\n"
         "Description: " (:public_description a))))
