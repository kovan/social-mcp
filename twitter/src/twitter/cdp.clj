(ns twitter.cdp
  (:require [clojure.data.json :as json]
            [clojure.string]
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

      ;; Up to 30 s: on a low-memory machine that is swapping, Chrome can
      ;; take well over 10 s to open its DevTools port.
      (< n 150)
      (do
        (Thread/sleep 200)
        (recur (inc n)))

      :else
      (throw (ex-info "Chrome DevTools endpoint did not start" {:port port})))))

(defn- endpoint-up? []
  (try (http-json (str "http://127.0.0.1:" port "/json/version")) true
       (catch Exception _ false)))

(defonce ^:private xvfb-proc (atom nil))

(defn- display-env
  "Environment for Chrome to find a display. The MCP server is often started
   without DISPLAY. Use the desktop session if one is running; otherwise
   start Xvfb (a virtual X server) if it is installed."
  []
  (let [env (System/getenv)
        uid (str (.getUid ^com.sun.security.auth.module.UnixSystem
                          (com.sun.security.auth.module.UnixSystem.)))
        wayland (first (sort (filter #(re-matches #"wayland-\d+" %)
                                     (or (seq (.list (java.io.File. (str "/run/user/" uid)))) []))))
        x11 (first (sort (filter #(re-matches #"X\d+" %)
                                 (or (seq (.list (java.io.File. "/tmp/.X11-unix"))) []))))]
    (cond
      (or (get env "DISPLAY") (get env "WAYLAND_DISPLAY")) {}
      wayland {"WAYLAND_DISPLAY" wayland "XDG_RUNTIME_DIR" (str "/run/user/" uid)
               "OZONE_PLATFORM_HINT" "wayland"}
      x11 {"DISPLAY" (str ":" (subs x11 1))}
      ;; Headless Chrome is refused by x.com (HTTP 403), so it is not an
      ;; option. A virtual X server runs the normal browser instead.
      (.canExecute (java.io.File. "/usr/bin/Xvfb"))
      (do (when-not (and @xvfb-proc (.isAlive ^Process @xvfb-proc))
            (reset! xvfb-proc
                    (.start (doto (ProcessBuilder. ["/usr/bin/Xvfb" ":99" "-screen" "0" "1280x900x24" "-nolisten" "tcp"])
                              (.redirectErrorStream true)
                              (.redirectOutput (java.io.File. "/dev/null")))))
            (Thread/sleep 1000))
          {"DISPLAY" ":99"})
      :else
      (throw (ex-info (str "No display for Chrome: no desktop session is running and Xvfb is not installed "
                           "(headless Chrome gets HTTP 403 from x.com). Log in to the desktop, or run: sudo apt install xvfb")
                      {})))))

(defn ensure-chrome! []
  ;; Launching chrome again on a profile that is already running does not start
  ;; a new browser: it opens one more window in the existing one. Reuse it.
  (when-not (or (and @chrome-proc (.isAlive @chrome-proc))
                (endpoint-up?))
    (let [dir (doto (java.io.File. "/home/k/.cache/social-mcp/twitter-chrome") .mkdirs)
          log (java.io.File. dir "chrome-launch.log")
          env (display-env)
          pb (doto (ProcessBuilder.
                    [chrome
                     (str "--remote-debugging-port=" port)
                     (str "--user-data-dir=" (.getAbsolutePath dir))
                     "--no-first-run"
                     "--no-default-browser-check"
                     "--disable-setuid-sandbox"
                     "--no-sandbox"
                     ;; This runs on a Raspberry Pi with under 1 GB of RAM:
                     ;; keep Chrome to as few and as small processes as
                     ;; possible. Images are not needed to read or post text.
                     "--enable-low-end-device-mode"
                     "--renderer-process-limit=1"
                     "--disable-site-isolation-trials"
                     "--disable-gpu"
                     "--in-process-gpu"
                     "--no-zygote"
                     "--disable-extensions"
                     "--disable-component-update"
                     "--disable-background-networking"
                     "--disable-sync"
                     "--disable-default-apps"
                     "--disable-features=Translate,OptimizationHints,MediaRouter,AutofillServerCommunication,OnDeviceHeadSuggest,site-per-process,SpareRendererForSitePerProcess,BackForwardCache,PaintHolding"
                     "--blink-settings=imagesEnabled=false"
                     "--autoplay-policy=user-gesture-required"
                     "--disk-cache-size=33554432"
                     "--window-size=1100,850"
                     ;; Start on an empty data: page, not the New Tab page, which
                     ;; costs a renderer process of its own. Not about:blank:
                     ;; other-tabs? would take it for another MCP's tab and
                     ;; never quit the browser.
                     "data:,"])
               (.redirectErrorStream true)
               (.redirectOutput log))
          _ (.putAll (.environment pb) env)
          proc (.start pb)]
      (reset! chrome-proc proc)
      (try
        (wait-for-chrome)
        (catch Exception e
          (let [tail (try (->> (clojure.string/split-lines (slurp log))
                               (filter #(re-find #"ERROR|FATAL" %))
                               (take-last 3)
                               (clojure.string/join "; "))
                          (catch Exception _ ""))]
            (when (.isAlive proc) (.destroy proc))
            (reset! chrome-proc nil)
            (throw (ex-info (str "Chrome DevTools endpoint did not start"
                                 (when (seq tail) (str ": " tail)))
                            {:port port})))))))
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
  ;; Do not download photos, avatars, video posters or video streams: the MCP
  ;; only reports their URLs (the src/poster attributes stay in the DOM).
  ;; imagesEnabled=false already stops most images; this also covers CSS
  ;; backgrounds and anything that slips through.
  (call! conn "Network.enable")
  (call! conn "Network.setBlockedURLs"
         {:urls ["*://pbs.twimg.com/*" "*://video.twimg.com/*"
                 "*.m3u8*" "*.mp4*" "*.m4s*"]})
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
