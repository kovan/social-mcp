(ns twitter.cdp
  (:require [clojure.data.json :as json]
            [clojure.string]
            [twitter.cookies :as cookies])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers
            HttpResponse HttpResponse$BodyHandlers WebSocket WebSocket$Listener]
           [java.util.concurrent CompletableFuture TimeUnit]))

;; The Chromium binary itself, not the /usr/bin/chromium launcher script. That
;; script sources /etc/chromium.d and prepends flags that undo the low-memory
;; setup below (--force-renderer-accessibility, --enable-gpu-rasterization,
;; --load-extension). /opt/google/chrome/chrome is only a symlink to it.
(def ^:private chrome
  (or (first (filter #(.canExecute (java.io.File. ^String %))
                     ["/usr/lib/chromium/chromium" "/opt/google/chrome/chrome"]))
      "/opt/google/chrome/chrome"))
(def ^:private port 9232)
(def ^:private client (HttpClient/newHttpClient))
(def ^:private profile-dir (java.io.File. "/home/k/.cache/social-mcp/twitter-chrome"))

(defn- with-browser-lock
  "Run f while holding a lock shared by every Twitter MCP process, so that two
   of them never launch Chrome, or close its last tabs, at the same time."
  [f]
  (.mkdirs ^java.io.File profile-dir)
  (with-open [file (java.io.RandomAccessFile. (java.io.File. ^java.io.File profile-dir "mcp.lock") "rw")
              _lock (.lock (.getChannel file))]
    (f)))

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
                    (.start (doto (ProcessBuilder. ["/usr/bin/setsid" "/usr/bin/Xvfb" ":99" "-screen" "0" "1280x900x24" "-nolisten" "tcp"])
                              (.redirectErrorStream true)
                              (.redirectOutput (java.io.File. "/dev/null")))))
            (Thread/sleep 1000))
          {"DISPLAY" ":99"})
      :else
      (throw (ex-info (str "No display for Chrome: no desktop session is running and Xvfb is not installed "
                           "(headless Chrome gets HTTP 403 from x.com). Log in to the desktop, or run: sudo apt install xvfb")
                      {})))))

(defn- profile-in-use?
  "True when a live Chrome owns our profile, even if its DevTools port does not
   answer (yet). SingletonLock is a symlink to <hostname>-<pid>; it can be stale
   after a crash, so check that the pid is really a Chrome on this profile."
  []
  (try
    (let [target (str (java.nio.file.Files/readSymbolicLink
                       (.toPath (java.io.File. ^java.io.File profile-dir "SingletonLock"))))
          pid (re-find #"\d+$" target)]
      (clojure.string/includes? (slurp (str "/proc/" pid "/cmdline"))
                                (str "--user-data-dir=" profile-dir)))
    (catch Exception _ false)))

(defn- launch-chrome! []
  (let [dir profile-dir
        log (java.io.File. ^java.io.File dir "chrome-launch.log")
        env (display-env)
        pb (doto (ProcessBuilder.
                  ;; setsid: Chrome must outlive this MCP process, because
                  ;; other sessions share it.
                  ["/usr/bin/setsid" chrome
                   (str "--remote-debugging-port=" port)
                   (str "--user-data-dir=" (.getAbsolutePath ^java.io.File dir))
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
                   ;; costs a renderer process of its own.
                   "data:,"])
             (.redirectErrorStream true)
             (.redirectOutput log))
        _ (.putAll (.environment pb) env)
        proc (.start pb)]
    (try
      (wait-for-chrome)
      (catch Exception e
        (let [tail (try (->> (clojure.string/split-lines (slurp log))
                             (filter #(re-find #"ERROR|FATAL" %))
                             (take-last 3)
                             (clojure.string/join "; "))
                        (catch Exception _ ""))]
          (when (.isAlive proc) (.destroy proc))
          (throw (ex-info (str "Chrome DevTools endpoint did not start"
                               (when (seq tail) (str ": " tail)))
                          {:port port})))))))

(defn ensure-chrome!
  "Make sure the one shared Chrome is running. It is launched only when no
   Chrome owns the profile; otherwise the running one is reused."
  []
  (when-not (endpoint-up?)
    (with-browser-lock
      (fn []
        (cond
          (endpoint-up?) nil               ; another MCP process launched it
          (profile-in-use?) (wait-for-chrome) ; running, but slow to answer
          :else (launch-chrome!)))))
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

(defn- other-tabs? [target-id]
  (some (fn [{:keys [id type]}]
          (and (= type "page") (not= id target-id)))
        (http-json (str "http://127.0.0.1:" port "/json/list"))))

(defn close!
  "Close the DevTools socket and the tab itself. Closing only the socket
   leaves the tab open in the browser window. The browser keeps running: every
   operation uses the same instance. Chrome exits with its last tab, so leave
   an empty one open."
  [{:keys [ws target-id]}]
  (try (.sendClose ^WebSocket ws WebSocket/NORMAL_CLOSURE "done")
       (catch Exception _))
  (when target-id
    (try
      (with-browser-lock
        (fn []
          (when-not (other-tabs? target-id)
            (http-json (str "http://127.0.0.1:" port "/json/new?data:,") :put))
          (.send client
                 (-> (HttpRequest/newBuilder
                      (URI/create (str "http://127.0.0.1:" port "/json/close/" target-id)))
                     (.timeout (java.time.Duration/ofSeconds 5))
                     .GET .build)
                 (HttpResponse$BodyHandlers/ofString))
          ;; /json/close answers before the tab is gone; wait, so the next
          ;; process to take the lock does not count it as open.
          (loop [n 0]
            (when (and (< n 25)
                       (some #(= target-id (:id %))
                             (http-json (str "http://127.0.0.1:" port "/json/list"))))
              (Thread/sleep 200)
              (recur (inc n))))))
      (catch Exception _))))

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
