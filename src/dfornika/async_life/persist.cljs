(ns dfornika.async-life.persist
  "Browser storage for rule maps: localStorage, the page URL, files."
  (:require [cljs.reader :as reader]
            [clojure.string :as str]
            [dfornika.async-life.rules :as rules]))

(def ^:private storage-key "async-life/saved-rules")

(def ^:private hash-prefix "#rules=")

(def ^:private panel-key "async-life/panel-open")

(def ^:private panel-width-key "async-life/panel-width")

(def ^:private sound-key "async-life/sound")

(def ^:private pinned-key "async-life/pinned-open")

;; ---------------------------------------------------------------------------
;; localStorage

(defn read-saved
  "Saved rule maps by name. Entries that no longer validate are dropped."
  []
  (try
    (let [text  (.getItem js/localStorage storage-key)
          saved (when text (reader/read-string text))]
      (if (map? saved)
        (into {}
              (keep (fn [[k v]]
                      (let [{:keys [errors] :as result} (rules/validate v)]
                        (when (and (string? k) (empty? errors))
                          [k (:rules result)]))))
              saved)
        {}))
    (catch :default e
      (js/console.warn "Couldn't read saved rules" e)
      {})))

(defn write-saved! [saved]
  (try
    (.setItem js/localStorage storage-key (pr-str saved))
    (catch :default e
      (js/console.warn "Couldn't save rules" e))))

(defn read-panel-open
  "Whether the control panel was showing last time (default true)."
  []
  (try
    (not= "false" (.getItem js/localStorage panel-key))
    (catch :default _ true)))

(defn write-panel-open! [open?]
  (try
    (.setItem js/localStorage panel-key (str (boolean open?)))
    (catch :default _ nil)))

(def ^:private folded-key "async-life/folded")

(defn read-folded
  "Ids (keywords) of the panel groups folded away last time."
  []
  (try
    (->> (str/split (or (.getItem js/localStorage folded-key) "") #",")
         (remove str/blank?)
         (map keyword)
         set)
    (catch :default _ #{})))

(defn write-folded! [ids]
  (try
    (.setItem js/localStorage folded-key (str/join "," (map name (sort ids))))
    (catch :default _ nil)))

(defn read-pinned-open
  "Whether the matrix and physics stayed open above the tabs (default true)."
  []
  (try
    (not= "false" (.getItem js/localStorage pinned-key))
    (catch :default _ true)))

(defn write-pinned-open! [open?]
  (try
    (.setItem js/localStorage pinned-key (str (boolean open?)))
    (catch :default _ nil)))

(defn read-sound
  "Whether sound was on last time, and its volume. Off by default."
  []
  (let [default {:on? false :volume 0.4}]
    (try
      (let [[on v] (some-> (.getItem js/localStorage sound-key) (.split ":"))
            v      (js/parseFloat v)]
        (if on
          {:on? (= on "on") :volume (if (js/isFinite v) (-> v (max 0) (min 1)) 0.4)}
          default))
      (catch :default _ default))))

(defn write-sound! [{:keys [on? volume]}]
  (try
    (.setItem js/localStorage sound-key (str (if on? "on" "off") ":" volume))
    (catch :default _ nil)))

(defn read-panel-width
  "The panel width in pixels the user dragged it to, or nil for the default."
  []
  (try
    (let [w (js/parseFloat (.getItem js/localStorage panel-width-key))]
      (when (js/isFinite w) w))
    (catch :default _ nil)))

(defn write-panel-width! [w]
  (try
    (if w
      (.setItem js/localStorage panel-width-key (str (js/Math.round w)))
      (.removeItem js/localStorage panel-width-key))
    (catch :default _ nil)))

;; ---------------------------------------------------------------------------
;; URL

(defn share-url
  "This page's address with the rules in the fragment."
  [rs]
  (str (.-origin js/location) (.-pathname js/location)
       hash-prefix (js/encodeURIComponent (rules/compact-edn rs))))

(defn show-url!
  "Put `url` in the address bar without reloading or adding history."
  [url]
  (.replaceState js/history nil "" url))

(defn url-rules-text
  "EDN text from the page address, if it carries rules."
  []
  (let [h (.-hash js/location)]
    (when (str/starts-with? h hash-prefix)
      (try
        (js/decodeURIComponent (subs h (count hash-prefix)))
        (catch :default _ nil)))))

(defn copy-text!
  "Copy to the clipboard. Returns a promise."
  [text]
  (if-let [^js clipboard (.-clipboard js/navigator)]
    (.writeText clipboard text)
    (js/Promise.reject (js/Error. "No clipboard"))))

;; ---------------------------------------------------------------------------
;; Files

(defn- file-name [rs]
  (let [slug (-> (str (:name rs))
                 str/lower-case
                 (str/replace #"[^a-z0-9]+" "-")
                 (str/replace #"^-+|-+$" ""))]
    (str (if (str/blank? slug) "rules" slug) ".edn")))

(defn download!
  "Save the rules as a formatted .edn file."
  [rs]
  (let [blob (js/Blob. #js [(rules/format-edn rs)] #js {:type "application/edn"})
        url  (js/URL.createObjectURL blob)
        ^js a (js/document.createElement "a")]
    (set! (.-href a) url)
    (set! (.-download a) (file-name rs))
    (.click a)
    (js/setTimeout #(js/URL.revokeObjectURL url) 1000)))

(defn read-file
  "Promise of a File's text."
  [^js file]
  (.text file))
