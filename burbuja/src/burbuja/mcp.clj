(ns burbuja.mcp
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [burbuja.forum :as forum]
            [burbuja.media :as media])
  (:import [java.io BufferedReader InputStreamReader StringWriter PrintWriter])
  (:gen-class))

;; Listings are numbered items ("N. title" then indented lines, the first URL
;; being the thread's). Dropping already-handled threads saves re-reading
;; dozens of entries every loop round.
(defn- expand-glob
  "A path whose file name has * matches those files in its directory."
  [^String path]
  (let [f (java.io.File. path)]
    (if-not (str/includes? (.getName f) "*")
      [f]
      (let [re (re-pattern (str/join ".*" (map #(java.util.regex.Pattern/quote %)
                                               (str/split (.getName f) #"\*" -1))))]
        (->> (.listFiles (or (.getParentFile f) (java.io.File. ".")))
             (filter #(re-matches re (.getName ^java.io.File %))))))))

(defn- excluded-ids [paths]
  (when-not (str/blank? paths)
    (into #{}
          (comp (map str/trim)
                (mapcat expand-glob)
                (filter #(.exists ^java.io.File %))
                (mapcat #(str/split-lines (slurp %)))
                (keep #(second (re-find #"^(\d+)\t" %))))
          (str/split paths #","))))

(defn- drop-excluded [text path]
  (let [ids (excluded-ids path)]
    (if (or (empty? ids) (not (string? text)))
      text
      (let [item-start? #(re-find #"^\d+\. " %)
            blocks (partition-by (let [n (atom 0)]
                                   (fn [line]
                                     (when (or (item-start? line) (re-find #"^(#|\S|$)" line))
                                       (swap! n inc))
                                     @n))
                                 (str/split-lines text))
            thread-id (fn [block]
                        (some #(second (re-find #"/temas/[^\s]*\.(\d+)/" %)) block))
            drop? (fn [block] (and (item-start? (first block))
                                   (contains? ids (thread-id block))))
            kept (remove drop? blocks)
            hidden (- (count blocks) (count kept))]
        (str (str/join "\n" (apply concat kept))
             "\n\n(" hidden " threads already listed in " path " hidden; section counts are before filtering)")))))

(def ^:private tools
  [{:name "read_thread"
    :description "Read a thread from burbuja.info forum. Returns posts with author, date, content, and the number of thanks each post has received when it has any. Images and videos appear as [image: URL] and [video: URL]; open them with view_image and view_video. Pass /page-N in the URL for other pages."
    :inputSchema {:type "object"
                  :properties {:thread_url {:type "string"
                                            :description "Full thread URL, e.g. https://www.burbuja.info/inmobiliaria/temas/example.12345/"}}
                  :required ["thread_url"]}}
   {:name "view_image"
    :description "Look at images from a post: returns the pictures themselves, so you can describe them or read the text in them. Use the URLs shown as [image: URL] by read_thread. Animated GIFs come back as 4 frames."
    :inputSchema {:type "object"
                  :properties {:image_urls {:type "array"
                                            :items {:type "string"}
                                            :minItems 1
                                            :maxItems 6
                                            :description "Image URLs, up to 6"}}
                  :required ["image_urls"]}}
   {:name "view_video"
    :description "Look at a video from a post (YouTube, Twitter/X, TikTok, Instagram, forum attachments and other sites yt-dlp supports): returns its title, timestamped frames, and its subtitles, or an automatic transcript of up to 10 minutes when it has none. Can take a minute or more. A tweet or Instagram post may hold only photos, in which case it reports that there is no video."
    :inputSchema {:type "object"
                  :properties {:video_url {:type "string"
                                           :description "Video or post URL"}
                               :frames {:type "number"
                                        :description "Number of frames, spread evenly (default 8, max 20)"}
                               :start {:type "string"
                                       :description "Only from this point, as seconds or mm:ss (optional)"}
                               :end {:type "string"
                                     :description "Only up to this point, as seconds or mm:ss (optional)"}}
                  :required ["video_url"]}}
   {:name "list_alerts"
    :description "List recent alerts from burbuja.info, grouped by kind: quotes of your posts, @mentions of you, thanks received (the Zanx reaction, burbuja's equivalent of a like), replies to threads you follow, and new followers. Defaults to quotes, mentions and thanks."
    :inputSchema {:type "object"
                  :properties {:pages {:type "number"
                                       :description "Number of alert pages to fetch (default 3, max 10)"}
                               :hours {:type "number"
                                       :description "Only show alerts from the last N hours (optional, omit for all)"}
                               :types {:type "string"
                                       :description "Comma-separated alert kinds to include: quote, mention, reaction (thanks), reply, follow, or all. Default \"quote,mention,reaction\"."}}}}
   {:name "list_new_posts"
    :description "List threads with new posts on burbuja.info (whats-new feed), with author, start date, replies and last-post age. Without hours, returns the first page (30 threads). With hours, follows the feed's pages until activity is older than that window, marking threads created within it as [NEW THREAD]."
    :inputSchema {:type "object"
                  :properties {:hours {:type "number"
                                       :description "Only threads with activity in the last N hours, fetching as many pages as needed (optional)"}
                               :max_pages {:type "number"
                                           :description "Safety cap on feed pages to fetch (default 1 without hours, 15 with hours; max 30)"}
                               :new_threads_only {:type "boolean"
                                                  :description "With hours, keep only threads created within the window"}
                               :exclude_file {:type "string"
                                              :description "Coverage file path(s), comma-separated, * allowed in the file name, whose lines start with a thread ID (ID<TAB>...); those threads are left out of the listing. Missing files are ignored (optional)"}}}}
   {:name "list_trending"
    :description "List today's trending threads on burbuja.info. Returns thread titles and URLs."
    :inputSchema {:type "object"
                  :properties {:exclude_file {:type "string"
                                              :description "Coverage file path(s), comma-separated, * allowed in the file name, whose lines start with a thread ID (ID<TAB>...); those threads are left out of the listing. Missing files are ignored (optional)"}}}}
   {:name "list_hoy"
    :description "Read burbuja.info's daily digest (/hoy/, \"Los debates de hoy\"): threads grouped by section (searched today in Spain, opened today, still being discussed), each with an editorial headline, a one-paragraph summary of the conversation, subforum and reply count, and the Google trend it matches when any."
    :inputSchema {:type "object"
                  :properties {:date {:type "string"
                                      :description "Day to read as YYYY-MM-DD (optional, default today)"}
                               :exclude_file {:type "string"
                                              :description "Coverage file path(s), comma-separated, * allowed in the file name, whose lines start with a thread ID (ID<TAB>...); those threads are left out of the listing. Missing files are ignored (optional)"}}}}
   {:name "list_forum_threads"
    :description "List threads from a specific burbuja.info forum/subforum, including author, replies, views, latest activity, and pagination."
    :inputSchema {:type "object"
                  :properties {:forum_url {:type "string"
                                           :description "Full forum URL, e.g. https://www.burbuja.info/inmobiliaria/forums/historia/"}
                               :page {:type "number"
                                      :description "Forum page number (default 1)"}
                               :max_results {:type "number"
                                             :description "Maximum threads to return from the page (default 50, max 100)"}}
                  :required ["forum_url"]}}
   {:name "reply_comment"
    :description "Reply to a specific post on burbuja.info. The full original post is quoted automatically, unless the message already contains its own [QUOTE] block (e.g. a partial quote), in which case only the message is posted."
    :inputSchema {:type "object"
                  :properties {:post_url {:type "string"
                                          :description "URL of the post to reply to, e.g. https://www.burbuja.info/inmobiliaria/temas/example.12345/post-67890 or https://www.burbuja.info/inmobiliaria/posts/67890/"}
                               :message {:type "string"
                                         :description "Reply text (BBCode supported)"}
                               :thread_url {:type "string"
                                            :description "Expected thread URL. If provided, the reply will fail if the post does not belong to this thread. Use this to prevent posting to the wrong thread."}}
                  :required ["post_url" "message"]}}
   {:name "create_thread"
    :description "Create a new thread on burbuja.info in a specific forum/subforum."
    :inputSchema {:type "object"
                  :properties {:forum_url {:type "string"
                                           :description "URL of the forum to post in, e.g. https://www.burbuja.info/inmobiliaria/bolsa-e-inversiones/ or https://www.burbuja.info/inmobiliaria/foro-de-economia/"}
                               :title {:type "string"
                                       :description "Thread title"}
                               :message {:type "string"
                                         :description "Thread body text (BBCode supported)"}}
                  :required ["forum_url" "title" "message"]}}
   {:name "delete_post"
    :description "Delete one of your own posts on burbuja.info."
    :inputSchema {:type "object"
                  :properties {:post_url {:type "string"
                                          :description "URL of the post to delete, e.g. https://www.burbuja.info/inmobiliaria/posts/67890/"}}
                  :required ["post_url"]}}
   {:name "report_post"
    :description "Report a post on burbuja.info to the forum moderators, with a reason."
    :inputSchema {:type "object"
                  :properties {:post_url {:type "string"
                                          :description "URL of the post to report, e.g. https://www.burbuja.info/inmobiliaria/posts/67890/"}
                               :reason {:type "string"
                                        :description "Why the post is being reported (shown to moderators)"}
                               :thread_url {:type "string"
                                            :description "Expected thread URL. If provided, the report will fail if the post does not belong to this thread."}}
                  :required ["post_url" "reason"]}}
   {:name "edit_post"
    :description "Edit one of your own posts on burbuja.info. Replaces the full post body with the provided text."
    :inputSchema {:type "object"
                  :properties {:post_url {:type "string"
                                          :description "URL of the post to edit, e.g. https://www.burbuja.info/inmobiliaria/posts/67890/"}
                               :message {:type "string"
                                         :description "New full post body text (BBCode supported)"}
                               :thread_url {:type "string"
                                            :description "Expected thread URL. If provided, the edit will fail if the post does not belong to this thread."}}
                  :required ["post_url" "message"]}}
   {:name "user_posts"
    :description "Search for recent posts by a specific burbuja.info username. Returns post titles, snippets, dates, and URLs."
    :inputSchema {:type "object"
                  :properties {:username {:type "string"
                                          :description "The burbuja.info username to search for"}
                               :max_results {:type "number"
                                             :description "Maximum number of results to return (default 20)"}}
                  :required ["username"]}}
   {:name "list_my_posts"
    :description "List recent posts by the currently authenticated burbuja.info account. Uses the profile's recent-content feed, so newly published posts appear immediately with exact URLs."
    :inputSchema {:type "object"
                  :properties {:max_results {:type "number"
                                             :description "Maximum number of results to return (default 20, max 100)"}}}}
   {:name "list_conversations"
    :description "List your private conversations (mensajes privados) on burbuja.info, with title, participants, latest activity, and unread status."
    :inputSchema {:type "object" :properties {}}}
   {:name "read_conversation"
    :description "Read a private conversation (mensaje privado) on burbuja.info. Returns messages with author, date, and content. Pass /page-N in the URL for other pages."
    :inputSchema {:type "object"
                  :properties {:conversation_url {:type "string"
                                                   :description "Full conversation URL, e.g. https://www.burbuja.info/inmobiliaria/conversations/example.12345/"}}
                  :required ["conversation_url"]}}
   {:name "reply_conversation"
    :description "Reply to a private conversation (mensaje privado) on burbuja.info."
    :inputSchema {:type "object"
                  :properties {:conversation_url {:type "string"
                                                   :description "Full conversation URL, e.g. https://www.burbuja.info/inmobiliaria/conversations/example.12345/"}
                               :message {:type "string"
                                         :description "Reply text (BBCode supported)"}}
                  :required ["conversation_url" "message"]}}])

(defn- respond [id result]
  {:jsonrpc "2.0" :id id :result result})

(defn- error-response [id code message]
  {:jsonrpc "2.0" :id id :error {:code code :message message}})

(defn- tool-result
  "`result` is text, or a vector of MCP content blocks."
  [result & {:keys [error?]}]
  {:content (if (string? result) [{:type "text" :text result}] result)
   :isError (boolean error?)})

(defn- validate-tool-arguments! [name arguments]
  (when-let [tool (some #(when (= name (:name %)) %) tools)]
    (let [arguments (or arguments {})
          required (get-in tool [:inputSchema :required])
          missing (->> required
                       (filter (fn [argument]
                                 (let [value (get arguments (keyword argument))]
                                   (or (nil? value)
                                       (and (string? value) (str/blank? value))))))
                       vec)]
      (when (seq missing)
        (throw (ex-info
                 (str "Missing required argument"
                      (when (< 1 (count missing)) "s")
                      " for " name ": "
                      (str/join ", " missing))
                 {:type ::invalid-arguments
                  :tool name
                  :missing missing}))))))

(defn- handle-initialize [id _params]
  (respond id
    {:protocolVersion "2024-11-05"
     :capabilities {:tools {}}
     :serverInfo {:name "burbuja-mcp" :version "0.1.0"}
     :instructions "MCP server for burbuja.info forum. Uses Chrome cookies for authentication - make sure you're logged in to burbuja.info in Chrome."}))

(defn- handle-tools-list [id _params]
  (respond id {:tools tools}))

(defn- handle-tools-call [id {:keys [name arguments]}]
  (try
    (validate-tool-arguments! name arguments)
    (let [result (case name
                   "read_thread"
                   (forum/read-thread (:thread_url arguments))

                   "view_image"
                   (let [urls (:image_urls arguments)]
                     (media/view-images (if (string? urls) [urls] urls)))

                   "view_video"
                   (media/view-video (:video_url arguments)
                                     :frames (when-let [n (:frames arguments)]
                                               (int (if (string? n) (parse-long n) n)))
                                     :start (:start arguments)
                                     :end (:end arguments))

                   "list_alerts"
                   (let [pages (when-let [p (:pages arguments)]
                                 (min (max (int (if (string? p) (parse-long p) p)) 1) 10))
                         hours (when-let [h (:hours arguments)]
                                 (if (string? h) (parse-double h) (double h)))]
                     (forum/list-alerts (or pages 3) hours (:types arguments)))

                   "list_new_posts"
                   (let [hours (when-let [h (:hours arguments)]
                                 (if (string? h) (parse-double h) (double h)))
                         pages (when-let [p (:max_pages arguments)]
                                 (min (max (int (if (string? p) (parse-long p) p)) 1) 30))
                         new-only (let [v (:new_threads_only arguments)]
                                    (or (true? v) (= "true" v)))]
                     (drop-excluded (forum/list-new-posts hours (or pages (if hours 15 1)) new-only)
                                    (:exclude_file arguments)))

                   "list_trending"
                   (drop-excluded (forum/list-trending) (:exclude_file arguments))

                   "list_hoy"
                   (drop-excluded (forum/list-hoy :date (:date arguments)) (:exclude_file arguments))

                   "list_forum_threads"
                   (let [page (when-let [p (:page arguments)]
                                (int (if (string? p) (parse-long p) p)))
                         max-r (when-let [m (:max_results arguments)]
                                 (int (if (string? m) (parse-long m) m)))]
                     (forum/list-forum-threads (:forum_url arguments)
                                                :page (or page 1)
                                                :max-results (or max-r 50)))

                   "reply_comment"
                   (forum/reply-comment (:post_url arguments) (:message arguments)
                                        :expected-thread (:thread_url arguments))

                   "create_thread"
                   (forum/create-thread (:forum_url arguments) (:title arguments) (:message arguments))

                   "delete_post"
                   (forum/delete-post (:post_url arguments))

                   "report_post"
                   (forum/report-post (:post_url arguments) (:reason arguments)
                                      :expected-thread (:thread_url arguments))

                   "edit_post"
                   (forum/edit-post (:post_url arguments) (:message arguments)
                                    :expected-thread (:thread_url arguments))

                   "user_posts"
                   (let [max-r (when-let [m (:max_results arguments)]
                                 (int (if (string? m) (parse-long m) m)))]
                     (forum/user-posts (:username arguments)
                                       :max-results (or max-r 20)))

                   "list_my_posts"
                   (let [max-r (when-let [m (:max_results arguments)]
                                 (int (if (string? m) (parse-long m) m)))]
                     (forum/my-posts :max-results (or max-r 20)))

                   "list_conversations"
                   (forum/list-conversations)

                   "read_conversation"
                   (forum/read-conversation (:conversation_url arguments))

                   "reply_conversation"
                   (forum/reply-conversation (:conversation_url arguments) (:message arguments))

                   (throw (ex-info (str "Unknown tool: " name) {})))]
      (respond id (tool-result result)))
    (catch clojure.lang.ExceptionInfo e
      ;; Bad links are routine for the media tools, so no stack trace for them.
      (if (or (= ::invalid-arguments (:type (ex-data e)))
              (#{"view_image" "view_video"} name))
        (respond id (tool-result (str "Error: " (.getMessage e)) :error? true))
        (let [sw (java.io.StringWriter.)
              pw (java.io.PrintWriter. sw)]
          (.printStackTrace e pw)
          (respond id (tool-result (str "Error: " (.getMessage e) "\n\n" (.toString sw))
                                   :error? true)))))
    (catch Exception e
      (let [sw (java.io.StringWriter.)
            pw (java.io.PrintWriter. sw)]
        (.printStackTrace e pw)
        (respond id (tool-result (str "Error: " (.getMessage e) "\n\n" (.toString sw)) :error? true))))))

(defn- handle-message [msg]
  (let [{:keys [id method params]} msg]
    (case method
      "initialize"                (handle-initialize id params)
      "notifications/initialized" nil
      "tools/list"                (handle-tools-list id params)
      "tools/call"                (handle-tools-call id params)
      "ping"                      (respond id {})
      ;; unknown
      (if id
        (error-response id -32601 (str "Method not found: " method))
        nil))))

(defn- write-response [resp]
  (let [out System/out
        line (str (json/write-str resp) "\n")]
    (.write out (.getBytes line "UTF-8"))
    (.flush out)))

(defn -main [& _args]
  (let [reader (BufferedReader. (InputStreamReader. System/in))]
    (loop []
      (when-let [line (.readLine reader)]
        (when-not (str/blank? line)
          (try
            (let [msg (json/read-str line :key-fn keyword)
                  resp (handle-message msg)]
              (when resp
                (write-response resp)))
            (catch Exception e
              (binding [*out* *err*]
                (println "Error processing message:" (.getMessage e))))))
        (recur)))))
