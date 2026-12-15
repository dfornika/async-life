(ns dfornika.async-life.scripting
  "Compiles script code with SCI, a Clojure interpreter. This namespace is
  its own build module, loaded only when a script is turned on, so SCI
  doesn't weigh on the page otherwise.

  Scripts run sandboxed: plain Clojure plus the helpers in
  `dfornika.async-life.script`, with no access to JavaScript, the page or
  the network. That matters because rule maps travel in share links."
  (:require [sci.core :as sci]
            [dfornika.async-life.script :as script]))

(defn- describe-error [e]
  (let [{:keys [line column]} (ex-data e)
        msg (or (ex-message e) (str e))]
    (str (when line (str "Line " line (when column (str ", column " column)) ": "))
         msg)))

(defn compile-script
  "Evaluate `code`, which should produce a function of one argument.
  Returns {:f f} or {:error message}."
  [code]
  (try
    (let [ctx (sci/init {:namespaces {'user script/helpers}})
          f   (sci/eval-string* ctx code)]
      (if (fn? f)
        {:f f}
        {:error (str "The code should give a function, like (fn [{:keys [t]}] {...}), but it gave "
                     (pr-str f))}))
    (catch :default e
      {:error (describe-error e)})))

(defn call
  "Call a compiled script, turning a thrown error into {:error message}."
  [f input]
  (try
    {:result (f input)}
    (catch :default e
      {:error (describe-error e)})))
