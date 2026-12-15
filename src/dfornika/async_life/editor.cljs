(ns dfornika.async-life.editor
  "A CodeMirror 6 editor for EDN and ClojureScript: syntax colours,
  matching brackets, undo, ⌘/Ctrl+Enter to submit. Lives in its own build
  module (`:editor`), fetched the first time an editor shows; until then,
  or if it can't load, the UI shows a plain textarea."
  (:require ["@codemirror/state" :refer [EditorState Compartment Annotation]]
            ["@codemirror/view" :refer [EditorView keymap drawSelection
                                        highlightActiveLine]]
            ["@codemirror/commands" :refer [defaultKeymap history historyKeymap
                                            indentWithTab]]
            ["@codemirror/language" :refer [syntaxHighlighting HighlightStyle
                                            bracketMatching indentOnInput]]
            ["@lezer/highlight" :refer [tags]]
            ["@nextjournal/lang-clojure" :refer [clojure]]))

(def ^:private highlight
  ;; colours that sit with the app's dark panel
  (.define HighlightStyle
           (clj->js [{:tag (.-keyword tags)                :color "#9fb4ff"}
                     {:tag (.-atom tags)                   :color "#9fb4ff"}
                     {:tag (.-string tags)                 :color "#9be3b0"}
                     {:tag (.-number tags)                 :color "#ffc58a"}
                     {:tag (.-bool tags)                   :color "#ffc58a"}
                     {:tag (.-null tags)                   :color "#ffc58a"}
                     {:tag (.-lineComment tags)            :color "#6c7192" :fontStyle "italic"}
                     {:tag (.-comment tags)                :color "#6c7192" :fontStyle "italic"}
                     {:tag (.-definitionKeyword tags)      :color "#e59bff"}
                     {:tag (.-bracket tags)                :color "#8a8fa8"}
                     {:tag (.-meta tags)                   :color "#e59bff"}])))

(def ^:private theme
  (.theme EditorView
          (clj->js {"&"                     {:fontSize        "12.5px"
                                             :backgroundColor "#090a12"
                                             :color           "#e6e8f2"
                                             :border          "1px solid #2a2d42"
                                             :borderRadius    "6px"}
                    "&.cm-focused"          {:outline     "none"
                                             :borderColor "#7c9cff"}
                    ".cm-scroller"          {:fontFamily "ui-monospace, \"SF Mono\", Menlo, Consolas, monospace"
                                             :lineHeight "1.45"}
                    ".cm-content"           {:caretColor "#e6e8f2" :padding "6px 0"}
                    ".cm-cursor"            {:borderLeftColor "#e6e8f2"}
                    ".cm-activeLine"        {:backgroundColor "rgba(124,156,255,0.06)"}
                    ".cm-matchingBracket"   {:backgroundColor "rgba(124,156,255,0.35)"
                                             :outline         "none"}
                    ".cm-nonmatchingBracket" {:backgroundColor "rgba(255,90,120,0.4)"}
                    "&.cm-focused .cm-selectionBackground, .cm-selectionBackground, ::selection"
                    {:backgroundColor "rgba(124,156,255,0.3)"}})
          #js {:dark true}))

(def ^:private external
  ;; marks changes made by `set-value!`, so they don't call :on-change
  (.define Annotation))

(defn mount!
  "Put an editor in DOM element `el`. Options: :value, :read-only?,
  :min-height (CSS), :max-height (CSS), :on-change (gets the text),
  :on-submit (⌘/Ctrl+Enter). Returns an object for `set-value!`,
  `set-read-only!`, `set-handlers!` and `destroy!`."
  [^js el {:keys [value read-only? min-height max-height] :as opts}]
  (let [!handlers (atom (select-keys opts [:on-change :on-submit]))
        ro        (Compartment.)
        submit    #js {:key "Mod-Enter"
                       :run (fn [^js view]
                              (when-let [f (:on-submit @!handlers)]
                                (f (.. view -state -doc toString)))
                              true)}
        size      (.theme EditorView
                          (clj->js {"&"            {:minHeight (or min-height "180px")
                                                    :maxHeight (or max-height "420px")}
                                    ".cm-scroller" {:overflow "auto"}}))
        listener  (.. EditorView -updateListener
                      (of (fn [^js u]
                            (when (and (.-docChanged u)
                                       ;; skip changes `set-value!` made
                                       (not (some (fn [^js tr] (.annotation tr external)) (.-transactions u))))
                              (when-let [f (:on-change @!handlers)]
                                (f (.. u -state -doc toString)))))))
        state     (.create EditorState
                           #js {:doc        (or value "")
                                :extensions #js [(history)
                                                 (drawSelection)
                                                 (highlightActiveLine)
                                                 (indentOnInput)
                                                 (bracketMatching)
                                                 (syntaxHighlighting highlight)
                                                 (clojure)
                                                 (.of keymap (.concat #js [submit indentWithTab]
                                                                      defaultKeymap historyKeymap))
                                                 (.of (.-lineWrapping EditorView) true)
                                                 (.of ro (.of (.-readOnly EditorState) (boolean read-only?)))
                                                 theme
                                                 size
                                                 listener]})
        view      (EditorView. #js {:state state :parent el})]
    #js {:view view :ro ro :handlers !handlers}))

(defn set-value!
  "Replace the text, unless it's already `value`."
  [^js ed value]
  (let [^js view (.-view ed)
        doc      (.. view -state -doc toString)]
    (when (not= doc value)
      (.dispatch view #js {:changes     #js {:from 0 :to (.-length doc) :insert (or value "")}
                           :annotations (.of external true)}))))

(defn set-read-only! [^js ed read-only?]
  (.dispatch (.-view ed)
             #js {:effects (.reconfigure (.-ro ed) (.of (.-readOnly EditorState) (boolean read-only?)))}))

(defn set-handlers!
  "Swap in new :on-change and :on-submit functions (they close over
  component state that changes)."
  [^js ed handlers]
  (reset! (.-handlers ed) handlers))

(defn destroy! [^js ed]
  (.destroy (.-view ed)))

(def api
  "What the UI loads lazily (see `shadow.lazy`)."
  {:mount!          mount!
   :set-value!      set-value!
   :set-read-only!  set-read-only!
   :set-handlers!   set-handlers!
   :destroy!        destroy!})
