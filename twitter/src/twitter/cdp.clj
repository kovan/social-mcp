(ns twitter.cdp
  (:require [clojure.data.json :as json]
            [twitter.cookies :as cookies])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers
            HttpResponse HttpResponse$BodyHandlers WebSocket WebSocket$Listener]
           [java.util.concurrent CompletableFuture TimeUnit]))

(def ^:private chrome "/opt/google/chrome/chrome")
(def ^:private port 9232)
(def ^:private client (HttpClient/newHttpClient))
(defonce ^:private chrome-proc (atom nil))

(defn- http-json
  ([url] (http-json url :get))
  ([url method]
   (let [builder (-> (HttpRequest/newBuilder (URI/create url))
                     (.timeout (java.time.Duration/ofSeconds 10)))
         req (case method
               :put (-> builder (.PUT (HttpRequest$BodyPublishers/noBody)) .build)
               (-> builder .GET .build))
         resp (.send client req (HttpResponse$BodyHandlers/ofString))]
     (json/read-str (.body resp) :key-fn keyword))))

(defn- wait-for-chrome []
  (loop [n 0]
    (cond
      (try
        (http-json (str "http://127.0.0.1:" port "/json/version"))
        true
        (catch Exception _ false))
      true

      (< n 50)
      (do
        (Thread/sleep 200)
        (recur (inc n)))

      :else
      (throw (ex-info "Chrome DevTools endpoint did not start" {:port port})))))

(defn- endpoint-up? []
  (try (http-json (str "http://127.0.0.1:" port "/json/version")) true
       (catch Exception _ false)))

(defn ensure-chrome! []
  ;; Launching chrome again on a profile that is already running does not start
  ;; a new browser: it opens one more window in the existing one. Reuse it.
  (when-not (or (and @chrome-proc (.isAlive @chrome-proc))
                (endpoint-up?))
    (let [dir (doto (java.io.File. "/home/k/.cache/social-mcp/twitter-chrome") .mkdirs)
          proc (.start (ProcessBuilder.
                        [chrome
                         (str "--remote-debugging-port=" port)
                         (str "--user-data-dir=" (.getAbsolutePath dir))
                         "--no-first-run"
                         "--no-default-browser-check"
                         "--disable-setuid-sandbox"
                         "--no-sandbox"]))]
      (reset! chrome-proc proc)
      (wait-for-chrome)))
  true)

(defrecord Listener [responses events buffer]
  WebSocket$Listener
  (onText [_ ws data last?]
    (swap! buffer str data)
    (when last?
      (try
        (let [payload @buffer
              _ (reset! buffer "")
              msg (json/read-str payload :key-fn keyword)]
          (if-let [id (:id msg)]
            (when-let [f (get @responses id)]
              (.complete ^CompletableFuture f msg)
              (swap! responses dissoc id))
            (when-let [method (:method msg)]
              (swap! events (fn [xs]
                              (let [ys (conj (or xs []) {:method method :params (:params msg)})]
                                (if (> (count ys) 250) (subvec (vec ys) (- (count ys) 250)) ys)))))))
        (catch Exception _)))
    (.request ws 1)
    nil))

(defn open-page! []
  (ensure-chrome!)
  (let [target (http-json (str "http://127.0.0.1:" port "/json/new?about:blank") :put)
        responses (atom {})
        events (atom [])
        buffer (atom "")
        ids (atom 0)
        listener (->Listener responses events buffer)
        ws (-> client
               (.newWebSocketBuilder)
               (.buildAsync (URI/create (:webSocketDebuggerUrl target)) listener)
               (.get 10 TimeUnit/SECONDS))]
    (.request ws 1)
    {:ws ws :responses responses :events events :ids ids :target-id (:id target)}))

(defn call!
  ([conn method] (call! conn method {}))
  ([{:keys [ws responses ids]} method params]
   (let [id (swap! ids inc)
         f (CompletableFuture.)]
     (swap! responses assoc id f)
     (.get (.sendText ^WebSocket ws (json/write-str {:id id :method method :params params}) true)
           10 TimeUnit/SECONDS)
     (let [resp (.get f 30 TimeUnit/SECONDS)]
       (when-let [err (:error resp)]
         (throw (ex-info (str "CDP error calling " method ": " (:message err)) err)))
       (:result resp)))))

(defn quit-browser!
  "Close the whole automation browser so no window is left behind. It is
   relaunched on demand by ensure-chrome!."
  []
  (try
    (let [{:keys [webSocketDebuggerUrl]} (http-json (str "http://127.0.0.1:" port "/json/version"))
          ws (-> client (.newWebSocketBuilder)
                 (.buildAsync (URI/create webSocketDebuggerUrl)
                              (reify WebSocket$Listener))
                 (.get 5 TimeUnit/SECONDS))]
      (.get (.sendText ^WebSocket ws (json/write-str {:id 1 :method "Browser.close"}) true)
            5 TimeUnit/SECONDS)
      (Thread/sleep 500))
    (catch Exception _))
  (when-let [p @chrome-proc]
    (.waitFor ^Process p 5 TimeUnit/SECONDS)
    (when (.isAlive ^Process p) (.destroy ^Process p)))
  (reset! chrome-proc nil))

(defn- other-tabs?
  "Another MCP process may be using the same browser."
  [target-id]
  (try
    (some (fn [{:keys [id type url]}]
            (and (= type "page") (not= id target-id)
                 (re-find #"^(https?:|about:blank)" (or url ""))))
          (http-json (str "http://127.0.0.1:" port "/json/list")))
    (catch Exception _ false)))

(defn close!
  "Close the DevTools socket and the tab itself. Closing only the socket
   leaves the tab open in the browser window."
  [{:keys [ws target-id]}]
  (try (.sendClose ^WebSocket ws WebSocket/NORMAL_CLOSURE "done")
       (catch Exception _))
  (when target-id
    (try
      (.send client
             (-> (HttpRequest/newBuilder
                  (URI/create (str "http://127.0.0.1:" port "/json/close/" target-id)))
                 (.timeout (java.time.Duration/ofSeconds 5))
                 .GET .build)
             (HttpResponse$BodyHandlers/ofString))
      (catch Exception _)))
  (when-not (other-tabs? target-id)
    (quit-browser!)))

(defn- logged-in-profile?
  "True when the automation profile already holds its own X session."
  [conn]
  (some #(= "auth_token" (:name %))
        (:cookies (call! conn "Network.getCookies" {:urls ["https://x.com/"]}))))

(defn init-page! [conn]
  (call! conn "Page.enable")
  (call! conn "Runtime.enable")
  (when-not (logged-in-profile? conn)
    (let [cks (for [{:keys [name value host path]} (distinct (concat
                                                              (cookies/get-cookies ".x.com")
                                                              (cookies/get-cookies ".twitter.com")))]
                {:name name
                 :value value
                 :domain host
                 :path (or path "/")
                 :secure true})]
      (call! conn "Network.setCookies" {:cookies (vec cks)})))
  conn)

(defn navigate! [conn url]
  (call! conn "Page.navigate" {:url url})
  (Thread/sleep 4500)
  conn)

(defn eval! [conn expression]
  (get-in (call! conn "Runtime.evaluate"
                 {:expression expression
                  :awaitPromise true
                  :returnByValue true})
          [:result :value]))

(defn wait-until!
  [conn expression timeout-ms]
  (let [deadline (+ (System/currentTimeMillis) timeout-ms)]
    (loop []
      (let [v (try (eval! conn expression) (catch Exception _ false))]
        (cond
          v v
          (< (System/currentTimeMillis) deadline) (do (Thread/sleep 500) (recur))
          :else false)))))
