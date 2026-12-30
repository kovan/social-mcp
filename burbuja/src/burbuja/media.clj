(ns burbuja.media
  "Lets the model look at images and videos. Images are returned as MCP image
  blocks; a video becomes a set of timestamped frames plus its subtitles, or a
  local Whisper transcript when it has none.

  URLs come from forum posts, so they are untrusted: only public http(s) hosts
  are fetched, and downloaded files are checked by their magic bytes before
  ffmpeg opens them.

  Needs curl, ffmpeg, ffprobe and yt-dlp. Transcription is optional: run
  scripts/setup-whisper.sh once to enable it."
  (:require [burbuja.forum :as forum]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io File]
           [java.net InetAddress]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util Base64]
           [java.util.concurrent TimeUnit]))

(def ^:private max-image-side 1568)
(def ^:private max-frame-side 768)
(def ^:private max-passthrough-bytes 1500000)
(def ^:private max-transcribe-seconds 600)
(def ^:private max-transcript-chars 15000)

;; --- Processes and temporary files ---

(defn- run
  "Runs a command, returning {:exit :out :err}. Kills it after `timeout` seconds."
  [timeout & args]
  (let [out (File/createTempFile "media-out" ".txt")
        err (File/createTempFile "media-err" ".txt")]
    (try
      (let [proc (-> (ProcessBuilder. ^java.util.List (mapv str args))
                     (.redirectInput (File. "/dev/null"))
                     (.redirectOutput out)
                     (.redirectError err)
                     (.start))]
        (when-not (.waitFor proc timeout TimeUnit/SECONDS)
          (run! #(.destroyForcibly ^java.lang.ProcessHandle %)
                (iterator-seq (.iterator (.descendants proc))))
          (.destroyForcibly proc)
          (throw (ex-info (str (first args) " timed out after " timeout "s") {})))
        {:exit (.exitValue proc) :out (slurp out) :err (str/trim (slurp err))})
      (finally (.delete out) (.delete err)))))

(defn- with-temp-dir [f]
  (let [dir (.toFile (Files/createTempDirectory "burbuja-media"
                                                (make-array FileAttribute 0)))]
    (try (f dir)
         (finally (run! #(.delete ^File %) (reverse (file-seq dir)))))))

;; --- Fetching ---

(defn- public-address? [^InetAddress a]
  (let [b (mapv #(bit-and 0xff %) (.getAddress a))]
    (not (or (.isLoopbackAddress a) (.isAnyLocalAddress a) (.isLinkLocalAddress a)
             (.isSiteLocalAddress a) (.isMulticastAddress a)
             ;; CGNAT 100.64.0.0/10 and IPv6 unique local fc00::/7
             (and (= 4 (count b)) (= 100 (b 0)) (= 64 (bit-and 0xc0 (b 1))))
             (and (= 16 (count b)) (= 0xfc (bit-and 0xfe (b 0))))))))

(defn- url-host
  "Host of an http(s) URL. Parsed by regex because java.net.URI rejects the
  unescaped characters that image URLs in posts often contain."
  [url]
  (some-> (re-find #"(?i)^https?://([^/?#\\\s]+)" (str url))
          second
          (str/replace #"^.*@" "")
          (str/replace #":\d+$" "")
          str/lower-case))

(defn- check-url! [url]
  (let [host (url-host url)]
    (when (str/blank? host)
      (throw (ex-info (str "Not an http(s) URL: " url) {})))
    (let [addresses (try (InetAddress/getAllByName host)
                         (catch java.net.UnknownHostException _
                           (throw (ex-info (str "Unknown host: " host) {}))))]
      (when-not (every? public-address? addresses)
        (throw (ex-info (str "Refusing to fetch a private address: " host) {}))))
    url))

(defn- burbuja-url? [url]
  (boolean (some->> (url-host url) (re-find #"(?:^|\.)burbuja\.info$"))))

(defn- fetch!
  "Downloads url to file. Redirects are followed by hand so that each hop is
  checked. The forum's cookies are sent only to burbuja.info."
  [url ^File file max-bytes]
  (loop [url url hops 0]
    (check-url! url)
    (let [{:keys [exit out err]}
          (apply run 90
                 (concat ["curl" "-sS" "--globoff" "--proto" "=http,https"
                          "--max-time" "80" "--max-filesize" max-bytes
                          "-H" (str "User-Agent: " forum/ua)
                          "-o" (.getPath file)
                          "-w" "%{http_code} %{redirect_url}"]
                         (when (burbuja-url? url) ["-b" (forum/cookie-jar-path)])
                         ["--url" (str/replace url " " "%20")]))
          [status redirect] (str/split (str/trim out) #" " 2)]
      (cond
        (not (zero? exit))
        (throw (ex-info (str "Download failed: " err) {:url url}))

        (and (seq redirect) (< hops 5)) (recur redirect (inc hops))

        (not= "200" status)
        (throw (ex-info (str "HTTP " status " fetching " url) {:url url}))

        :else file))))

(defn- head-bytes [^File file n]
  (with-open [in (io/input-stream file)]
    (.readNBytes in n)))

(defn- file-kind
  "Identifies a file by its magic bytes: a MIME type, :video, or nil. Playlists
  and other text formats are nil on purpose: ffmpeg would follow the paths and
  URLs written in them."
  [^File file]
  (let [s (String. ^bytes (head-bytes file 16) "ISO-8859-1")
        at (fn [i t] (str/starts-with? (subs s (min i (count s))) t))]
    (cond
      (at 0 "\u00ff\u00d8\u00ff") "image/jpeg"
      (at 0 "\u0089PNG") "image/png"
      (at 0 "GIF8") "image/gif"
      (and (at 0 "RIFF") (at 8 "WEBP")) "image/webp"
      (or (at 4 "ftypavif") (at 4 "ftypavis")) "image/avif"
      (at 0 "BM") "image/bmp"
      (or (at 4 "ftyp") (at 4 "moov") (at 4 "styp")
          (at 0 "\u001aE\u00df\u00a3")            ; Matroska / WebM
          (at 0 "FLV")
          (at 0 "G")                              ; MPEG-TS sync byte 0x47
          (and (at 0 "RIFF") (at 8 "AVI "))) :video)))

;; --- ffmpeg ---

(defn- probe [^File file]
  (let [{:keys [out]} (run 30 "ffprobe" "-v" "error" "-protocol_whitelist" "file"
                           "-show_entries" "format=duration:stream=codec_type,width,height"
                           "-of" "json" (.getPath file))
        {:keys [streams format]} (json/read-str (if (str/blank? out) "{}" out) :key-fn keyword)
        video (first (filter #(= "video" (:codec_type %)) streams))]
    {:width (:width video)
     :height (:height video)
     :audio? (boolean (some #(= "audio" (:codec_type %)) streams))
     :duration (some-> (:duration format) parse-double)}))

(defn- image-block [^File file mime]
  {:type "image"
   :data (.encodeToString (Base64/getEncoder) (Files/readAllBytes (.toPath file)))
   :mimeType mime})

(defn- text-block [s] {:type "text" :text s})

(defn- to-jpeg!
  "Writes one frame of `in` as a JPEG at most `side` pixels long, on white so
  that dark text on a transparent background stays readable. Returns nil when
  there is no frame at that time."
  [^File in ^File out side at]
  (let [scale (str "scale=w='min(" side ",iw)':h='min(" side ",ih)'"
                   ":force_original_aspect_ratio=decrease:force_divisible_by=2")
        filters (str scale ",format=rgba,split[a][b];"
                     "[a]drawbox=c=white:t=fill:replace=1[bg];"
                     "[bg][b]overlay=format=auto,format=yuvj420p")]
    (apply run 60 (concat ["ffmpeg" "-v" "error" "-y" "-protocol_whitelist" "file"]
                          (when at ["-ss" at])
                          ["-i" (.getPath in) "-frames:v" "1"
                           "-filter_complex" filters "-q:v" "4" (.getPath out)]))
    (when (and (.exists out) (pos? (.length out))) out)))

(defn- decimal
  "x with at most two decimals and always a point, whatever the locale."
  [x]
  (str (/ (Math/round (* 100.0 x)) 100.0)))

(defn- clock [seconds]
  (let [s (long seconds)
        [h m s] [(quot s 3600) (quot (rem s 3600) 60) (rem s 60)]]
    (if (pos? h) (format "%d:%02d:%02d" h m s) (format "%d:%02d" m s))))

(defn- frame-times
  "n times spread over [from, to), each in the middle of its share."
  [from to n]
  (let [step (/ (- (double to) from) n)]
    (mapv #(+ from (* step (+ % 0.5))) (range n))))

(defn- frame-blocks
  "Text and image blocks for frames of file. `offset` is the position in the
  original video at which the file starts."
  [^File dir ^File file times offset]
  (->> times
       (map-indexed vector)
       (partition-all 4)
       (mapcat (fn [batch]
                 (doall (pmap (fn [[i t]]
                                [t (to-jpeg! file (io/file dir (str "frame-" i ".jpg"))
                                             max-frame-side (decimal t))])
                              batch))))
       (mapcat (fn [[t f]]
                 (when f [(text-block (str "Frame at " (clock (+ offset t))))
                          (image-block f "image/jpeg")])))
       vec))

;; --- Images ---

(defn- view-one-image [url]
  (with-temp-dir
    (fn [dir]
      (let [file (fetch! url (io/file dir "image") 25000000)
            kind (file-kind file)
            _ (when-not (string? kind)
                (throw (ex-info (if (= :video kind)
                                  "This is a video; use view_video"
                                  "The URL did not return an image")
                                {:url url})))
            {:keys [width height duration]} (probe file)
            label (text-block (str "Image: " url (when width (str " (" width "x" height ")"))))]
        (cond
          (and (= "image/gif" kind) duration (> duration 0.3))
          (into [(text-block (str "Animated GIF, " (decimal duration)
                                  "s: " url))]
                (frame-blocks dir file (frame-times 0 duration 4) 0))

          (and (#{"image/jpeg" "image/png" "image/webp"} kind)
               width (<= (max width height) max-image-side)
               (<= (.length ^File file) max-passthrough-bytes))
          [label (image-block file kind)]

          :else
          (if-let [jpeg (to-jpeg! file (io/file dir "image.jpg") max-image-side nil)]
            [label (image-block jpeg "image/jpeg")]
            (throw (ex-info "ffmpeg could not decode the image" {:url url}))))))))

(defn view-images
  "Content blocks for each image. One that fails is reported in place, without
  losing the others."
  [urls]
  (when (> (count urls) 6)
    (throw (ex-info "At most 6 images per call" {})))
  (let [results (doall (pmap #(try {:blocks (view-one-image %)}
                                   (catch Exception e
                                     {:error (str "Could not view " % ": " (.getMessage e))}))
                             urls))]
    (when (every? :error results)
      (throw (ex-info (str/join "\n" (map :error results)) {})))
    (vec (mapcat #(or (:blocks %) [(text-block (:error %))]) results))))

;; --- Subtitles and transcripts ---

(defn- parse-clock
  "Seconds from a number, \"95\", \"1:35\" or \"0:01:35.5\"."
  [v]
  (cond
    (nil? v) nil
    (number? v) (double v)
    (re-matches #"\d+(?::\d+){0,2}(?:\.\d+)?" (str/trim v))
    (reduce #(+ (* 60 %1) (parse-double %2)) 0.0 (str/split (str/trim v) #":"))
    :else (throw (ex-info (str "Invalid time: " v) {}))))

(defn- parse-vtt
  "Cues of a WebVTT file as [seconds text]. Automatic captions repeat each line
  in the next cue as they scroll; repeated lines are dropped."
  [vtt]
  (->> (str/split (str/replace vtt "\r" "") #"\n\n+")
       (keep (fn [block]
               (let [[before after] (split-with #(not (str/includes? % "-->")) (str/split-lines block))]
                 (when (seq after)
                   [(parse-clock (second (re-find #"([\d:]+\.\d+)\s+-->" (first after))))
                    (map #(-> % (str/replace #"<[^>]+>" "")
                              (str/replace "&nbsp;" " ") (str/replace "&gt;" ">")
                              (str/replace "&lt;" "<") (str/replace "&amp;" "&")
                              str/trim)
                         (rest after))]))))
       (reduce (fn [[cues previous] [t lines]]
                 (let [fresh (remove #(or (str/blank? %) (= % previous)) lines)]
                   (if (seq fresh)
                     [(conj cues [t (str/join " " fresh)]) (last fresh)]
                     [cues previous])))
               [[] nil])
       first))

(defn- format-cues
  "One timestamped line for every 20 seconds of speech."
  [cues]
  (let [text (->> cues
                  (partition-by #(quot (long (first %)) 20))
                  (map (fn [group] (str "[" (clock (ffirst group)) "] "
                                        (str/join " " (map second group)))))
                  (str/join "\n"))]
    (if (> (count text) max-transcript-chars)
      (str (subs text 0 max-transcript-chars)
           "\n[cut here; use start and end to read the rest]")
      text)))

(defn- choose-subtitles
  "Subtitle track to use, as [language automatic?]. Written subtitles win over
  automatic ones, and the video's own language over Spanish and English.
  Automatic tracks in other languages are machine translations."
  [{:keys [language subtitles automatic_captions]}]
  (let [pick (fn [tracks]
               (let [langs (remove #{"live_chat"} (map name (keys tracks)))]
                 (some (fn [wanted]
                         (when wanted
                           (or (some #{wanted} langs)
                               (some #(when (str/starts-with? % (str wanted "-")) %) langs))))
                       [language "es" "en"])))
        originals (filter #(str/ends-with? (name %) "-orig") (keys automatic_captions))]
    (or (when-let [l (pick subtitles)] [l false])
        (when-let [l (or (some-> (first originals) name) (pick automatic_captions))] [l true]))))

(def ^:private yt-dlp
  ["yt-dlp" "--ignore-config" "--no-playlist" "--no-progress" "--js-runtimes" "node"])

(defn- fetch-subtitles [^File dir ^File info-file [language automatic?]]
  (let [out (io/file dir "subs")]
    (.mkdir out)
    (apply run 60 (concat yt-dlp ["--load-info-json" (.getPath info-file) "--skip-download"
                                  (if automatic? "--write-auto-subs" "--write-subs")
                                  "--sub-langs" language
                                  "--sub-format" "vtt" "--convert-subs" "vtt"
                                  "-o" (str (.getPath out) "/s.%(ext)s")]))
    (some->> (.listFiles out)
             (filter #(str/ends-with? (.getName ^File %) ".vtt"))
             first slurp parse-vtt not-empty)))

(def ^:private whisper-python
  (io/file (or (System/getenv "BURBUJA_WHISPER_VENV")
               (str (System/getProperty "user.home") "/.local/share/burbuja-mcp/whisper"))
           "bin" "python"))

(defn- transcribe
  "Transcribes [from, to) of file as {:language :cues}, with times relative to
  the file."
  [^File dir ^File file from to]
  (let [wav (io/file dir "audio.wav")
        _ (run 120 "ffmpeg" "-v" "error" "-y" "-protocol_whitelist" "file"
               "-ss" from "-t" (- to from) "-i" (.getPath file)
               "-vn" "-ac" "1" "-ar" "16000" (.getPath wav))
        {:keys [exit out err]} (run 900 (.getPath ^File whisper-python) "-I"
                                    (.getAbsolutePath (io/file "scripts/transcribe.py"))
                                    (.getPath wav))]
    (when-not (zero? exit)
      (throw (ex-info (str "Transcription failed: " (last (str/split-lines err))) {})))
    (update (json/read-str out :key-fn keyword) :cues
            (partial mapv (fn [[t text]] [(+ from t) text])))))

;; --- Videos ---

(defn- video-info [^File dir url]
  (let [{:keys [exit out err]} (apply run 90 (concat yt-dlp ["-J" "--" url]))
        info (when (zero? exit) (json/read-str out :key-fn keyword))
        ;; A post with several videos (Instagram, Twitter) is a playlist.
        info (if (:entries info) (first (remove nil? (:entries info))) info)]
    (when-not info
      (throw (ex-info (str "No video found at " url ": "
                           (or (some-> (last (filter #(str/starts-with? % "ERROR") (str/split-lines err)))
                                       (str/replace #"; please report this issue.*" ""))
                               "yt-dlp returned nothing"))
                      {})))
    (when (:is_live info)
      (throw (ex-info "Live streams are not supported" {})))
    (spit (io/file dir "info.json") (json/write-str info))
    info))

(defn- download-video!
  "Downloads a small version of the video, or only [start, end) when given."
  [^File dir duration section audio?]
  (let [side (if (and duration (> duration 1800) (not section)) 240 480)
        small (str "[height<=" side "]")
        {:keys [err]}
        (apply run 600
               (concat yt-dlp
                       ["--load-info-json" (.getPath (io/file dir "info.json"))
                        "--max-filesize" "400M"
                        "-f" (if audio?
                               (str "b" small "/bv*" small "+ba/b/bv*+ba/bv*")
                               (str "bv" small "/b" small "/wv*/w"))
                        "-o" (str (.getPath dir) "/video.%(ext)s")]
                       (when section
                         ["--download-sections"
                          (str "*" (decimal (first section)) "-" (decimal (second section)))])))]
    (or (first (filter #(and (str/starts-with? (.getName ^File %) "video.")
                             (not (str/ends-with? (.getName ^File %) ".part")))
                       (.listFiles dir)))
        (throw (ex-info (str "Video download failed (or over 400 MB): "
                             (last (str/split-lines err))) {})))))

(defn view-video
  "Frames spread over the video, or over [start, end), with what is said in it."
  [url & {:keys [frames start end]}]
  (check-url! url)
  (let [n (min 20 (max 1 (or frames 8)))
        start (parse-clock start)
        end (parse-clock end)]
    (when (and end (>= (or start 0) end))
      (throw (ex-info "end must be after start" {})))
    (with-temp-dir
      (fn [dir]
        (let [;; Videos attached to posts need the forum's cookies.
              attached? (burbuja-url? url)
              info (when-not attached? (video-info dir url))
              duration (:duration info)
              _ (when (and duration start (>= start duration))
                  (throw (ex-info (str "The video lasts only " (clock duration)) {})))
              section (when (and duration (> duration 600) (or start end))
                        [(or start 0) (min duration (or end duration))])
              track (when info (choose-subtitles info))
              ;; Fetched before the video, whose audio is needed only without them.
              subtitles (when track
                          (try (fetch-subtitles dir (io/file dir "info.json") track)
                               (catch Exception _ nil)))
              file (if attached?
                     (fetch! url (io/file dir "video.bin") 400000000)
                     (download-video! dir duration section (nil? subtitles)))
              _ (when-not (= :video (file-kind file))
                  (throw (ex-info "The URL did not return a video" {:url url})))
              {:keys [audio?] file-duration :duration} (probe file)
              offset (if section (first section) 0)
              length (or file-duration (- (or duration 0) offset))
              from (if section 0 (or start 0))
              to (if section length (min length (or end length)))
              _ (when-not (< from to)
                  (throw (ex-info (str "Nothing to show in that range; the video lasts "
                                       (clock length)) {})))
              subtitle-cues (when subtitles
                              (filter (fn [[t _]] (<= (+ offset from) t (+ offset to))) subtitles))
              speech-to (min to (+ from max-transcribe-seconds))
              transcript (when (and (nil? subtitle-cues) audio? (.exists ^File whisper-python))
                           (try (transcribe dir file from speech-to)
                                (catch Exception e {:error (.getMessage e)})))
              speech
              (cond
                subtitle-cues
                (str "Subtitles (" (first track) (when (second track) ", automatic") "):\n"
                     (if (seq subtitle-cues) (format-cues subtitle-cues) "[none in this range]"))

                (:error transcript) (:error transcript)

                transcript
                (str "Transcript (automatic, " (:language transcript) "; may contain errors):\n"
                     (if (seq (:cues transcript))
                       (format-cues (map (fn [[t s]] [(+ offset t) s]) (:cues transcript)))
                       "[no speech detected]")
                     (when (< speech-to to)
                       (str "\n[transcribed only up to " (clock (+ offset speech-to))
                            "; use start for the rest]")))

                (not audio?) "No subtitles, and the video has no sound."
                :else "No subtitles. Run scripts/setup-whisper.sh to enable transcription.")
              images (frame-blocks dir file (frame-times from to n) offset)]
          (when (empty? images)
            (throw (ex-info "ffmpeg could not extract any frame" {:url url})))
          (into [(text-block
                  (str "Video: " (or (:title info) url)
                       "\nURL: " url
                       (when-let [who (or (:uploader info) (:channel info))] (str "\nBy: " who))
                       "\nDuration: " (clock (or duration length))
                       (when (or start end)
                         (str " (showing " (clock (+ offset from)) " to " (clock (+ offset to)) ")"))
                       (when-let [d (not-empty (:description info))]
                         (str "\nDescription: " (subs d 0 (min 500 (count d)))))
                       "\n\n" speech))]
                images))))))
