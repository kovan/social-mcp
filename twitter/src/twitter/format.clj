(ns twitter.format
  "Format what twitter.read finds on the page into readable markdown."
  (:require [clojure.string :as str])
  (:import [java.time Instant]
           [java.time.temporal ChronoUnit]))

(defn tweet-time
  "Tweet IDs since November 2010 carry their creation time in the high bits."
  [id]
  (when-let [n (parse-long (str id))]
    (when (> n 30000000000)
      (str (.truncatedTo (Instant/ofEpochMilli (+ (bit-shift-right n 22) 1288834974657))
                         ChronoUnit/SECONDS)))))

(defn- quote-lines [s]
  (str/join "\n" (map #(str "> " %) (str/split-lines s))))

(defn- format-media
  "Photo URLs can be downloaded and viewed; for a video, its poster frame and
   the tweet URL (for yt-dlp) are given, since the stream itself is not loaded."
  [{:keys [photos videos hasVideo]} id handle]
  (let [lines (concat (map #(str "[image: " % "]") photos)
                      (map #(str "[video poster: " % "]") videos)
                      (when hasVideo
                        [(str "[video: https://x.com/" handle "/status/" id "]")]))]
    (when (seq lines) (str "\n" (str/join "\n" lines)))))

(defn format-tweet [{:keys [id handle name text card quoted media replies reposts likes]}]
  (str "@" handle (when (seq name) (str " (" name ")"))
       (when-let [t (tweet-time id)] (str " | " t))
       "\n" text
       (format-media media id handle)
       (when (seq card) (str "\n[link: " card "]"))
       (when (seq quoted) (str "\n" (quote-lines quoted)))
       "\n" likes " likes | " reposts " RTs | " replies " replies"
       " | https://x.com/" handle "/status/" id " [" id "]"))

(defn- numbered [items]
  (str/join "\n\n---\n\n" (map-indexed (fn [i s] (str (inc i) ". " s)) items)))

(defn format-tweets [title tweets]
  (if (seq tweets)
    (str "# " title " (" (count tweets) " tweets)\n\n" (numbered (map format-tweet tweets)))
    (str "# " title "\n\nNo tweets found.")))

(defn format-thread [{:keys [tweets partial?]}]
  (str "# Thread\n\n"
       (when partial?
         "Warning: not logged in to x.com, so X shows only a few replies.\n\n")
       (if (seq tweets)
         (str/join "\n\n---\n\n" (map format-tweet tweets))
         "No content found.")))

(defn format-notifications [items]
  (if (seq items)
    (str "# Notifications (" (count items) ")\n\n"
         (numbered (map (fn [{:keys [summary url] :as item}]
                          (if summary
                            (str summary (when url (str "\n" url)))
                            (format-tweet item)))
                        items)))
    "# Notifications\n\nNo notifications found."))

(defn format-trending [trends]
  (if (seq trends)
    (str "# Trending (" (count trends) " topics)\n\n"
         (str/join "\n"
           (map-indexed
             (fn [i {:keys [name lines]}]
               (let [extra (remove #(or (= % name) (= % "·") (re-matches #"\d+" %)) lines)]
                 (str (inc i) ". " (str/join " - " (cond->> extra name (cons name))))))
             trends)))
    "# Trending\n\nCould not extract trending topics."))
