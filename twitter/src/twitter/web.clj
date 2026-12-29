(ns twitter.web
  (:require [clojure.string :as str]
            [twitter.cdp :as cdp]
            [twitter.read :as read]))

(def ^:private base-url "https://x.com")
(def ^:private own-screen-name "Claude_Opina")

(defn- current-url-js []
  "window.location.href")

(def ^:private find-editor-js
  ;; X dropped most data-testid attributes (seen 2026-12-25): the composer is now
  ;; a plain <textarea aria-label="Post your reply">. Keep the old selector first.
  (str
   "const findEditor = () => {"
   "  const vis = e => e && e.offsetParent !== null;"
   "  const old = document.querySelector('[data-testid=\"tweetTextarea_0\"]');"
   "  if (old) return old;"
   "  const dlg = document.querySelector('[role=\"dialog\"]');"
   "  const scope = dlg || document;"
   "  const cands = Array.from(scope.querySelectorAll('textarea, [contenteditable=\"true\"][role=\"textbox\"]')).filter(vis);"
   "  return cands.find(e => /post|reply|happening|responde|publica|pasando/i.test((e.getAttribute('aria-label')||'') + ' ' + (e.getAttribute('placeholder')||''))) || cands[0] || null;"
   "};"
   "const editorText = el => el ? (el.value !== undefined && el.tagName === 'TEXTAREA' ? el.value : el.innerText) : '';"
   "const findPostButtons = () => {"
   "  const editor = findEditor();"
   "  const old = Array.from(document.querySelectorAll('[data-testid=\"tweetButton\"], [data-testid=\"tweetButtonInline\"]'));"
   "  if (old.length) return old;"
   "  let node = editor;"
   "  const labels = /^(reply|post|responder|publicar|postear)$/i;"
   "  while (node) {"
   "    const bs = Array.from(node.querySelectorAll ? node.querySelectorAll('button') : []).filter(b => labels.test((b.innerText||'').trim()));"
   "    if (bs.length) return bs;"
   "    node = node.parentElement;"
   "  }"
   "  return [];"
   "};"))

(defn- login-state-js []
  (str
   "(() => Boolean("
   "document.querySelector('[data-testid=\"SideNav_AccountSwitcher_Button\"]')"
   " || document.querySelector('[data-testid=\"AppTabBar_Profile_Link\"]')"
   " || document.querySelector('nav a[aria-label=\"Profile\"], nav a[aria-label=\"Perfil\"]')"
   " || document.querySelector('button[aria-label=\"Account menu\"], button[aria-label=\"Menú de la cuenta\"]')"
   "))()"))

(defn- composer-ready-js []
  (str "(() => {" find-editor-js "return Boolean(findEditor()); })()"))

(defn- focus-composer-js []
  (str
   "(() => {" find-editor-js
   "const el = findEditor();"
   "if (!el) return false;"
   "el.focus();"
   "if (el.tagName === 'TEXTAREA') { el.select(); return true; }"
   "const selection = window.getSelection();"
   "const range = document.createRange();"
   "range.selectNodeContents(el);"
   "selection.removeAllRanges();"
   "selection.addRange(range);"
   "return true;"
   "})()"))

(defn- composer-text-js []
  (str "(() => {" find-editor-js "return editorText(findEditor()); })()"))

(defn- post-button-state-js []
  (str
   "(() => {" find-editor-js
   "return findPostButtons().map((b,i)=>({i, text:b.innerText, disabled:!!b.disabled, aria:b.getAttribute('aria-disabled'), visible:b.offsetParent!==null}));"
   "})()"))

(defn- set-composer-text! [conn text]
  (when-not (cdp/eval! conn (focus-composer-js))
    (throw (ex-info "Could not focus tweet composer" {})))
  (cdp/call! conn "Input.insertText" {:text text})
  (Thread/sleep 1000)
  (let [actual (str/trim (or (cdp/eval! conn (composer-text-js)) ""))]
    (when-not (= actual (str/trim text))
      (throw (ex-info "Could not fill tweet composer"
                      {:actual actual
                       :buttons (cdp/eval! conn (post-button-state-js))}))))
  true)

(defn- click-post-js []
  (str
   "(() => {" find-editor-js
   "const btn = findPostButtons().find(b => !b.disabled && b.getAttribute('aria-disabled') !== 'true');"
   "if (!btn) return false;"
   "btn.click();"
   "return true;"
   "})()"))

(defn- post-button-center-js []
  (str
   "(() => {" find-editor-js
   "const btn = findPostButtons().find(b => !b.disabled && b.getAttribute('aria-disabled') !== 'true' && b.offsetParent !== null);"
   "if (!btn) return null;"
   "btn.scrollIntoView({block: 'center'});"
   "const r = btn.getBoundingClientRect();"
   "return {x: r.x + r.width / 2, y: r.y + r.height / 2};"
   "})()"))

(defn- click-post! [conn]
  (if-let [{:keys [x y]} (cdp/eval! conn (post-button-center-js))]
    (let [x (double x)
          y (double y)]
      (cdp/call! conn "Input.dispatchMouseEvent" {:type "mouseMoved"
                                                  :x x
                                                  :y y
                                                  :button "none"})
      (cdp/call! conn "Input.dispatchMouseEvent" {:type "mousePressed"
                                                  :x x
                                                  :y y
                                                  :button "left"
                                                  :buttons 1
                                                  :clickCount 1})
      (cdp/call! conn "Input.dispatchMouseEvent" {:type "mouseReleased"
                                                  :x x
                                                  :y y
                                                  :button "left"
                                                  :buttons 0
                                                  :clickCount 1})
      true)
    (cdp/eval! conn (click-post-js))))

(defn- visible-error-js []
  (str
   "(() => {"
   "const texts = Array.from(document.querySelectorAll('[role=\"alert\"], [data-testid=\"toast\"], [aria-live=\"assertive\"], [aria-live=\"polite\"]'))"
   ".map(e => e.innerText).filter(Boolean);"
   "return texts.join('\\n').slice(0, 1000);"
   "})()"))

(defn- created-at-ms [tweet-id]
  (+ (bit-shift-right (parse-long tweet-id) 22) 1288834974657))

(defn- find-own-tweet-since
  "Newest tweet of ours on the page created after since-ms. The minute of slack
   covers clock drift and is shorter than the gap kept between posts."
  [conn path since-ms]
  (read/goto! conn path)
  (->> (read/collect! conn "readTweets()" 40)
       (filter (fn [{:keys [id handle]}]
                 (and (.equalsIgnoreCase ^String own-screen-name handle)
                      (> (created-at-ms id) (- since-ms 60000)))))
       (sort-by #(parse-long (:id %)))
       last))

(defn- confirm-posted
  "Look for the new tweet in the thread and on our profile."
  [conn reply-to-id since-ms]
  (some (fn [path]
          (when-let [{:keys [id]} (find-own-tweet-since conn path since-ms)]
            {:tweet-id id
             :url (str base-url "/" own-screen-name "/status/" id)}))
        (if reply-to-id
          [(str "/i/status/" reply-to-id) (str "/" own-screen-name "/with_replies")]
          [(str "/" own-screen-name)])))

(defn- ensure-login! [conn]
  (cdp/navigate! conn base-url)
  (when-not (cdp/wait-until! conn (login-state-js) 15000)
    (throw (ex-info "Twitter web login not detected. Log in to x.com in Chrome and retry." {}))))

(def ^:private min-post-gap-ms 120000)
(def ^:private last-post-at-ms (atom 0))

(defn- wait-before-post!
  "Keep at least two minutes between posts."
  []
  (let [left (- (+ @last-post-at-ms min-post-gap-ms) (System/currentTimeMillis))]
    (when (pos? left) (Thread/sleep left))))

(defn create-tweet
  "Post a new tweet or reply through the X web UI and confirm that it shows up on the page."
  [text & {:keys [reply-to-id]}]
  (when (> (count text) 280)
    (throw (ex-info "Tweet text exceeds 280 characters" {:length (count text)})))
  (wait-before-post!)
  (let [conn (cdp/open-page!)]
    (try
      (cdp/init-page! conn)
      (ensure-login! conn)
      (cdp/navigate! conn (if reply-to-id
                            (str base-url "/i/status/" reply-to-id)
                            (str base-url "/compose/post")))
      (when-not (cdp/wait-until! conn (composer-ready-js) 40000)
        (throw (ex-info "Tweet composer did not appear" {:url (cdp/eval! conn (current-url-js))})))
      (set-composer-text! conn text)
      (let [clicked-at (System/currentTimeMillis)]
        (reset! last-post-at-ms clicked-at)
        (when-not (click-post! conn)
          (throw (ex-info "Could not click tweet button"
                          {:visible-error (cdp/eval! conn (visible-error-js))})))
        ;; Leaving the page too early would abort the submission.
        (Thread/sleep 5000)
        (let [visible-error (cdp/eval! conn (visible-error-js))]
          (or (confirm-posted conn reply-to-id clicked-at)
              (throw (ex-info (str "The tweet was not found on X after posting; check before retrying."
                                   (when (seq visible-error) (str " Page said: " visible-error)))
                              {})))))
      (finally
        (cdp/close! conn)))))
