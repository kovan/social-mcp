(ns twitter.api
  "Twitter internal API access using Chrome cookies and bearer token."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.java.io :as io]
            [twitter.cdp :as cdp]
            [twitter.cookies :as cookies])
  (:import [java.net URLEncoder]
           [java.util.concurrent ThreadLocalRandom]))

;; Public bearer token embedded in Twitter's web app JS (same for all users)
(def ^:private bearer-token
  "AAAAAAAAAAAAAAAAAAAAANRILgAAAAAAnNwIzUejRCOuH5E6I8xnZz4puTs=1Zv7ttfk8LF81IUq16cHjhLTvJu4FA33AGWWjCpTnA")

(def ^:private ua
  "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/143.0.0.0 Safari/537.36")

;; --- State ---
(def ^:private cookie-jar (atom nil))
(def ^:private csrf-token (atom nil))
(def ^:private query-ids (atom {}))
(def ^:private last-create-at-ms (atom 0))
(def ^:private create-cooldown-until-ms (atom 0))

(def ^:private min-create-gap-ms 120000)
(def ^:private create-jitter-min-ms 1000)
(def ^:private create-jitter-max-ms 3000)
(def ^:private create-cooldown-min-ms 900000)
(def ^:private create-cooldown-max-ms 1800000)

(defn- now-ms []
  (System/currentTimeMillis))

(defn- random-long [lo hi-inclusive]
  (.nextLong (ThreadLocalRandom/current) lo (inc hi-inclusive)))

(defn- set-create-cooldown! [reason]
  (let [delay-ms (random-long create-cooldown-min-ms create-cooldown-max-ms)
        until (+ (now-ms) delay-ms)]
    (reset! create-cooldown-until-ms until)
    (binding [*out* *err*]
      (println (str "CreateTweet cooldown for " (long (/ delay-ms 1000))
                    "s after " reason)))
    until))

(defn- wait-before-create-tweet! []
  (let [now (now-ms)
        cooldown-left (- @create-cooldown-until-ms now)]
    (when (pos? cooldown-left)
      (throw (ex-info (str "Twitter create cooldown active for "
                           (long (Math/ceil (/ cooldown-left 1000.0)))
                           "s after previous anti-automation response")
                      {:cooldown-until-ms @create-cooldown-until-ms}))))
  (let [now (now-ms)
        gap-left (- min-create-gap-ms (- now @last-create-at-ms))
        jitter (random-long create-jitter-min-ms create-jitter-max-ms)
        delay-ms (+ (max 0 gap-left) jitter)]
    (when (pos? delay-ms)
      (binding [*out* *err*]
        (println (str "Sleeping " delay-ms "ms before CreateTweet...")))
      (Thread/sleep delay-ms))
    (reset! last-create-at-ms (now-ms))))

;; --- Cookie init ---
(defn- init-cookies! []
  (when-not @cookie-jar
    (let [cks-x (try (cookies/get-cookies ".x.com") (catch Exception _ []))
          cks-tw (try (cookies/get-cookies ".twitter.com") (catch Exception _ []))
          all-cks (distinct (concat cks-x cks-tw))
          ct0 (->> all-cks (filter #(= (:name %) "ct0")) first :value)
          f (java.io.File/createTempFile "tw-cookies" ".txt")]
      (.deleteOnExit f)
      (with-open [w (io/writer f)]
        (.write w "# Netscape HTTP Cookie File\n")
        (doseq [{:keys [name value path host]} all-cks]
          (when (seq value)
            (.write w (str host "\t"
                          (if (str/starts-with? host ".") "TRUE" "FALSE") "\t"
                          (or path "/") "\t"
                          "TRUE\t"
                          "0\t"
                          name "\t"
                          value "\n")))))
      (reset! cookie-jar (.getAbsolutePath f))
      (when ct0 (reset! csrf-token ct0))
      (binding [*out* *err*]
        (println (str "Loaded " (count all-cks) " cookies"
                      (when ct0 " (csrf ok)")))))))

;; --- Raw HTTP ---
(defn- curl-raw
  "Unauthenticated curl. Returns {:status :body}."
  [url]
  (let [body-file (java.io.File/createTempFile "tw-raw" ".html")
        args ["curl" "-sSL" "--max-time" "30"
              "-H" (str "User-Agent: " ua)
              "-o" (.getAbsolutePath body-file)
              "-w" "%{http_code}"
              url]
        pb (ProcessBuilder. ^java.util.List args)
        proc (.start pb)
        status-str (str/trim (slurp (.getInputStream proc)))
        _ (.waitFor proc)
        body (slurp body-file)]
    (.delete body-file)
    {:status (or (parse-long status-str) 0) :body body}))

(defn- curl-authed
  "Authenticated curl with bearer + csrf. Returns {:status :body :data}."
  [url & {:keys [method json-body form-body]}]
  (init-cookies!)
  (let [body-file (java.io.File/createTempFile "tw-api" ".json")
        args (cond-> ["curl" "-sS" "--max-time" "30"
                      "-b" @cookie-jar "-c" @cookie-jar
                      "-H" (str "Authorization: Bearer " bearer-token)
                      "-H" (str "x-csrf-token: " (or @csrf-token ""))
                      "-H" "x-twitter-active-user: yes"
                      "-H" "x-twitter-auth-type: OAuth2Session"
                      "-H" "x-twitter-client-language: en"
                      "-H" (str "User-Agent: " ua)
                      "-o" (.getAbsolutePath body-file)
                      "-w" "%{http_code}"]
               (= method :post)
               (into ["-X" "POST"])
               json-body
               (into ["-H" "Content-Type: application/json"
                      "-d" (json/write-str json-body)])
               form-body
               (into ["-H" "Content-Type: application/x-www-form-urlencoded"
                      "-d" form-body])
               true
               (conj url))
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

;; --- GraphQL bundle introspection ---
;;
;; X no longer emits <script src="..."> in the x.com HTML, so the old approach
;; (fetch the markup, regex out the bundle URLs) matches nothing: query-ids
;; stays empty and every operation dies with
;;   "Query ID not found for TweetDetail. Available: "
;; with an empty list after "Available:".
;;
;; Ground truth is what the real browser loads, so discovery now goes through
;; CDP. Everything downstream is unchanged: same regexes, same atoms.

(def ^:private op-metadata (atom {}))

(def ^:private cache-file
  (io/file (System/getProperty "user.home")
           ".cache" "social-mcp" "twitter-graphql.json"))

(def ^:private cache-ttl-ms (* 24 60 60 1000))

(def ^:private probe-ops
  ["CreateTweet" "TweetDetail" "SearchTimeline" "HomeTimeline" "UserByScreenName"])

(defn- load-cache!
  "Read the query ID cache. With allow-stale? the TTL is ignored: since X's
   2026-12 frontend rewrite (abs.twimg.com/x-web/) the bundles no longer carry
   the legacy queryId table, so rediscovery finds nothing while the cached IDs
   keep working. A stale cache beats an empty one."
  ([] (load-cache! false))
  ([allow-stale?]
  (try
    (when (.exists cache-file)
      (let [m (json/read-str (slurp cache-file))
            saved-at (get m "saved-at")
            qids (get m "query-ids")
            meta (get m "op-metadata")]
        (when (and (number? saved-at)
                   (or allow-stale?
                       (< (- (now-ms) saved-at) cache-ttl-ms))
                   (seq qids))
          {:query-ids qids
           :op-metadata (into {} (for [[op v] meta]
                                   [op {:features (vec (get v "features"))
                                        :toggles (vec (get v "toggles"))}]))})))
    (catch Exception _ nil))))

(defn- save-cache! []
  (try
    (.mkdirs (.getParentFile cache-file))
    (spit cache-file (json/write-str {"saved-at" (now-ms)
                                      "query-ids" @query-ids
                                      "op-metadata" @op-metadata}))
    (catch Exception e
      (binding [*out* *err*]
        (println "Could not write query ID cache:" (.getMessage e))))))

(defn- discover-bundle-urls []
  (let [via-cdp (try
                  (vec (cdp/script-urls!))
                  (catch Throwable e
                    (binding [*out* *err*]
                      (println "CDP bundle discovery failed:" (.getMessage e)))
                    []))]
    (if (seq via-cdp)
      via-cdp
      ;; Last resort: the old HTML scrape, in case X ever puts the tags back.
      (let [page (:body (curl-raw "https://x.com"))]
        (->> (re-seq #"https://abs\.twimg\.com/responsive-web/[^\s\"']*\.js" page)
             distinct
             vec)))))

(defn- prioritise-bundles
  "Entry bundles first: main.js carries most of the GraphQL operation table, so
   scan it before the route chunks in case the run is cut short."
  [urls]
  (vec (sort-by (fn [u] (cond
                          (str/includes? u "/main.") 0
                          (str/includes? u "/vendor.") 1
                          (str/includes? u "/i18n/") 3
                          :else 2))
                urls)))

(def ^:private qid-re
  #"queryId:\"([^\"]+)\",operationName:\"([^\"]+)\"")

(def ^:private op-meta-re
  #"e\.exports=\{queryId:\"([^\"]+)\",operationName:\"([^\"]+)\",operationType:\"[^\"]+\",metadata:\{featureSwitches:\[([^\]]*)\],fieldToggles:\[([^\]]*)\]")

(defn- scan-bundle!
  "Pull both query IDs and per-operation metadata out of one bundle body."
  [js]
  (doseq [[_ qid op-name] (re-seq qid-re js)]
    (swap! query-ids assoc op-name qid))
  (doseq [[_ _ op-name features-str toggles-str] (re-seq op-meta-re js)]
    (swap! op-metadata assoc op-name
           {:features (mapv second (re-seq #"\"([^\"]+)\"" features-str))
            :toggles (mapv second (re-seq #"\"([^\"]+)\"" toggles-str))})))

(defn- ensure-bundles!
  "Populate query-ids and op-metadata. Disk cache first, otherwise one
   browser-driven scan. Each bundle is fetched exactly once and yields both
   the query IDs and the feature/toggle metadata."
  []
  (when (empty? @query-ids)
    (if-let [c (or (load-cache!) (load-cache! true))]
      (do
        (reset! query-ids (:query-ids c))
        (reset! op-metadata (:op-metadata c))
        (binding [*out* *err*]
          (println (str "Loaded " (count @query-ids) " query IDs from cache"))))
      (let [urls (prioritise-bundles (discover-bundle-urls))]
        (binding [*out* *err*]
          (println (str "Scanning " (count urls) " JS bundles for GraphQL operations...")))
        (doseq [js (doall (pmap (fn [u] (try (:body (curl-raw u))
                                             (catch Exception _ nil)))
                                (take 200 urls)))]
          (when (seq js) (scan-bundle! js)))
        (binding [*out* *err*]
          (println (str "Extracted " (count @query-ids) " query IDs, "
                        (count @op-metadata) " with metadata"))
          (doseq [op probe-ops]
            (println (str "  " op " -> " (get @query-ids op "MISSING")))))
        (when (seq @query-ids) (save-cache!))))))

(defn- scan-fresh!
  "Rescan bundles, ignoring the cache entirely."
  []
  (let [urls (prioritise-bundles (discover-bundle-urls))]
    (doseq [js (doall (pmap (fn [u] (try (:body (curl-raw u))
                                         (catch Exception _ nil)))
                            (take 200 urls)))]
      (when (seq js) (scan-bundle! js)))))

(defn refresh-bundles!
  "Force a re-scan. Call this when X rotates its query IDs and calls start
   failing with 404."
  []
  (let [old-ids @query-ids old-meta @op-metadata]
    (reset! query-ids {})
    (reset! op-metadata {})
    (scan-fresh!)
    (if (seq @query-ids)
      (save-cache!)
      ;; Rescan found nothing: keep what we had rather than going dark.
      (let [c (load-cache! true)]
        (reset! query-ids (or (not-empty old-ids) (:query-ids c) {}))
        (reset! op-metadata (or (not-empty old-meta) (:op-metadata c) {}))))
    {:query-ids (count @query-ids) :with-metadata (count @op-metadata)}))

(defn- get-query-id [operation-name]
  (ensure-bundles!)
  (or (get @query-ids operation-name)
      (throw (ex-info (str "Query ID not found for " operation-name
                           ". Available: " (str/join ", " (sort (keys @query-ids))))
                      {}))))

(defn- features-for
  "Get feature flags dict for an operation. All set to true by default (Twitter expects them present)."
  [op-name]
  (ensure-bundles!)
  (let [feature-names (get-in @op-metadata [op-name :features] [])]
    (into {} (map (fn [f] [f true]) feature-names))))

(defn- field-toggles-for
  "Get field toggles dict for an operation."
  [op-name]
  (ensure-bundles!)
  (let [toggle-names (get-in @op-metadata [op-name :toggles] [])]
    (into {} (map (fn [t] [t false]) toggle-names))))

;; --- Public API functions ---

(defn- graphql-get
  "Make an authenticated GraphQL GET request with proper features."
  [op-name variables]
  (let [qid (get-query-id op-name)
        features (features-for op-name)
        toggles (field-toggles-for op-name)
        url (str "https://x.com/i/api/graphql/" qid "/" op-name
                 "?variables=" (URLEncoder/encode (json/write-str variables) "UTF-8")
                 "&features=" (URLEncoder/encode (json/write-str features) "UTF-8")
                 "&fieldToggles=" (URLEncoder/encode (json/write-str toggles) "UTF-8"))
        resp (curl-authed url)]
    (when (not= 200 (:status resp))
      (throw (ex-info (str op-name " failed: HTTP " (:status resp))
                      {:body (subs (:body resp) 0 (min 500 (count (:body resp))))})))
    (:data resp)))

(defn- graphql-post
  "Make an authenticated GraphQL POST request with proper features."
  [op-name variables]
  (let [qid (get-query-id op-name)
        features (features-for op-name)
        toggles (field-toggles-for op-name)
        body {"variables" variables
              "features" features
              "fieldToggles" toggles
              "queryId" qid}
        resp (curl-authed (str "https://x.com/i/api/graphql/" qid "/" op-name)
               :method :post
               :json-body body)]
    (when (not= 200 (:status resp))
      (throw (ex-info (str op-name " failed: HTTP " (:status resp))
                      {:body (subs (:body resp) 0 (min 500 (count (:body resp))))})))
    (when (seq (get-in resp [:data :errors]))
      (when (and (= op-name "CreateTweet")
                 (some #(= 226 (:code %)) (get-in resp [:data :errors])))
        (set-create-cooldown! "CreateTweet code 226"))
      (throw (ex-info (str op-name " failed: " (pr-str (get-in resp [:data :errors])))
                      {:body (subs (:body resp) 0 (min 1000 (count (:body resp))))})))
    (:data resp)))

(defn search-tweets
  "Search tweets. Returns raw API response. Uses POST (GET returns 404)."
  [query n & {:keys [sort]}]
  (graphql-post "SearchTimeline"
    {"rawQuery" query
     "count" n
     "querySource" "typed_query"
     "product" (or sort "Top")}))

(defn home-timeline
  "Get home timeline. Returns raw API response."
  [n]
  (graphql-get "HomeTimeline"
    {"count" n
     "includePromotedContent" false
     "latestControlAvailable" true
     "requestContext" "launch"}))

(defn tweet-detail
  "Get a tweet and its reply thread. Returns raw API response."
  [tweet-id]
  (graphql-get "TweetDetail"
    {"focalTweetId" tweet-id
     "with_rux_injections" false
     "rankingMode" "Relevance"
     "includePromotedContent" false
     "withCommunity" true
     "withQuickPromoteEligibilityTweetFields" false
     "withBirdwatchNotes" true
     "withVoice" true}))

(defn create-tweet
  "Post a new tweet or reply. Returns raw API response."
  [text & {:keys [reply-to-id]}]
  (wait-before-create-tweet!)
  (let [data (graphql-post "CreateTweet"
               (cond-> {"tweet_text" text
                        "dark_request" false
                        "media" {"media_entities" []
                                 "possibly_sensitive" false}
                        "semantic_annotation_ids" []}
                 reply-to-id
                 (assoc "reply"
                        {"in_reply_to_tweet_id" reply-to-id
                         "exclude_reply_user_ids" []})))
        tweet-id (get-in data [:data :create_tweet :tweet_results :result :rest_id])]
    (when-not tweet-id
      (set-create-cooldown! "empty CreateTweet tweet_results")
      (let [body (json/write-str data)]
        (throw (ex-info "CreateTweet returned no tweet id; tweet was not confirmed as published"
                        {:body (subs body 0 (min 1000 (count body)))}))))
    data))

(defn trending
  "Get trending topics. Returns raw API response."
  []
  (let [resp (curl-authed "https://x.com/i/api/2/guide.json?include_page_configuration=true&initial_tab_id=trending")]
    (when (not= 200 (:status resp))
      (throw (ex-info (str "Trending failed: HTTP " (:status resp)) {})))
    (:data resp)))

(defn follow-user
  "Follow a Twitter user by screen name."
  [screen-name]
  (let [sn (str/replace screen-name #"^@" "")
        resp (curl-authed "https://x.com/i/api/1.1/friendships/create.json"
               :method :post
               :form-body (str "screen_name=" (URLEncoder/encode sn "UTF-8") "&follow=true"))]
    (when (not= 200 (:status resp))
      (throw (ex-info (str "Follow failed: HTTP " (:status resp)) {})))
    (let [user (:data resp)]
      (str "Now following @" (or (:screen_name user) sn)
           (when-let [n (:name user)] (str " (" n ")"))))))

(defn notifications
  "Get recent notifications. Uses REST v2 endpoint (no GraphQL query ID needed).
   tab can be :all or :mentions (default :mentions for actual replies)."
  [n & {:keys [tab] :or {tab :mentions}}]
  (let [endpoint (if (= tab :all) "all" "mentions")
        resp (curl-authed (str "https://x.com/i/api/2/notifications/" endpoint ".json"
                               "?include_profile_interstitial_type=1"
                               "&include_blocking=1"
                               "&include_blocked_by=1"
                               "&include_followed_by=1"
                               "&include_mute_edge=1"
                               "&include_can_dm=1"
                               "&skip_status=1"
                               "&cards_platform=Web-12"
                               "&include_entities=1"
                               "&include_user_entities=1"
                               "&include_cards=1"
                               "&send_error_codes=1"
                               "&tweet_mode=extended"
                               "&include_ext_has_nft_avatar=1"
                               "&include_ext_is_blue_verified=1"
                               "&include_ext_verified_type=1"
                               "&count=" n))]
    (when (not= 200 (:status resp))
      (throw (ex-info (str "Notifications failed: HTTP " (:status resp)) {})))
    (:data resp)))
