(ns webaudio
  "Web Audio spec source (index.bs, Bikeshed) + MDN browser-compat-data ->
   resources/blzr/engine/webaudio.edn, the model every node in the catalog is
   derived from. Sources are pinned in bb/webaudio-sources.edn and fetched into
   .cache/. Every function below `fetch` is pure: text in, data out.

   bb webaudio:extract"
  (:require [babashka.fs :as fs]
            [babashka.process :refer [shell]]
            [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.pprint :as pp]
            [clojure.string :as str]))

;; ---- markup -> plain text ----------------------------------------------------

(defn plain
  "Bikeshed prose to plain text: autolinks, IDL refs, |vars| and tags."
  [s]
  (-> s
      (str/replace #"\{\{([^}|]*?)(?:\|([^}]*))?\}\}"
                   (fn [[_ ref text]] (or text (last (str/split ref #"/")))))
      (str/replace #"\[=([^=]*?)=\]" (fn [[_ t]] (last (str/split t #"/"))))
      (str/replace #"\|(\w+)\|" "$1")
      (str/replace #"<[^>]+>" "")
      (str/replace #"&lt;" "<")
      (str/replace #"&gt;" ">")
      (str/replace #"&amp;" "&")
      (str/replace #"\s+" " ")
      str/trim))

(defn- first-sentence [s]
  (some-> (re-find #"^.*?\.(?=\s|$)|^.*$" s) str/trim))

;; ---- IDL ---------------------------------------------------------------------

(defn- split-top-level
  "Comma split that keeps the comma inside record<K, V>."
  [s]
  (loop [[c & more] s, depth 0, cur "", out []]
    (cond
      (nil? c)                    (filterv seq (map str/trim (conj out cur)))
      (= c \<)                    (recur more (inc depth) (str cur c) out)
      (= c \>)                    (recur more (dec depth) (str cur c) out)
      (and (= c \,) (zero? depth)) (recur more depth "" (conj out cur))
      :else                       (recur more depth (str cur c) out))))

(defn- idl-value [s]
  (try (edn/read-string s) (catch Exception _ s)))

(defn- parse-arg [s]
  (let [[_ opt type nm dflt] (re-matches #"(?s)(optional\s+)?(.+?)\s+(\w+)(?:\s*=\s*(.+))?" s)]
    (cond-> {:name nm :type type}
      opt  (assoc :optional? true)
      dflt (assoc :default (idl-value dflt)))))

(defn- parse-member [kind s]
  (let [s (str/trim (str/replace s #"\s+" " "))]
    (if (= kind :dictionary)
      (when-let [[_ req type nm dflt] (re-matches #"(required\s+)?(.+?)\s+(\w+)(?:\s*=\s*(.+))?" s)]
        (cond-> {:name nm :type type}
          req  (assoc :required? true)
          dflt (assoc :default (idl-value dflt))))
      (or (when-let [[_ ro type nm] (re-matches #"(readonly\s+)?attribute\s+(.+?)\s+(\w+)" s)]
            {:name nm :kind :attribute :type type :readonly? (boolean ro)})
          (when-let [[_ args] (re-matches #"constructor\s*\((.*)\)" s)]
            {:kind :constructor :args (mapv parse-arg (split-top-level args))})
          (when-let [[_ ret nm args] (re-matches #"(?!getter|setter|stringifier)(.+?)\s+(\w+)\s*\((.*)\)" s)]
            {:name nm :kind :method :returns ret :args (mapv parse-arg (split-top-level args))})))))

(defn parse-idl
  "One IDL block -> definitions. Only what the node model needs: interfaces,
   dictionaries and enums; callbacks and typedefs are skipped."
  [idl]
  (let [idl (-> idl (str/replace #"//[^\n]*" "") (str/replace #"\[[^\]]*\]" " "))]
    (for [[_ kind nm parent body] (re-seq #"(?s)(interface|dictionary|enum)\s+(\w+)\s*(?::\s*(\w+))?\s*\{(.*?)\};" idl)
          :let [kind (keyword kind)]]
      (if (= kind :enum)
        {:kind :enum :name nm :values (mapv second (re-seq #"\"([^\"]*)\"" body))}
        {:kind kind :name nm :inherits parent
         :members (into [] (keep (partial parse-member kind)) (str/split body #";"))}))))

(defn idl-index
  "{[kind name] definition} over every <xmp class=idl> block; repeated or
   partial definitions merge their members in order of appearance."
  [bs]
  (->> (re-seq #"(?s)<xmp class=\"idl\">(.*?)</xmp>" bs)
       (mapcat (comp parse-idl second))
       (group-by (juxt :kind :name))
       (reduce-kv (fn [m k defs]
                    (assoc m k (assoc (first defs) :members (into [] (distinct) (mapcat :members defs)))))
                  {})))

;; ---- tables, docs and throw sites ------------------------------------------

(def ^:private f32-max 3.4028235e38)

(defn macro-value
  "A table cell. The spec writes them in a small, closed vocabulary."
  [v]
  (let [p (-> v (str/replace #"<[^>]+>" "") (str/replace #"[\"\\()]" "") str/trim)]
    (cond
      (re-find #"most-negative-single-float" v) (- f32-max)
      (re-find #"most-positive-single-float" v) f32-max
      (re-find #"^-.*Nyquist" p)                :-nyquist
      (re-find #"Nyquist" p)                    :nyquist
      (re-find #"AutomationRate/a-rate" v)      :a-rate
      (re-find #"AutomationRate/k-rate" v)      :k-rate
      (re-find #"maxDelayTime" v)               :max-delay-time
      (re-find #"AudioNode/numberOfOutputs" v)  :number-of-outputs
      (re-find #"^approx\s*-?[\d.]+$" p)        (parse-double (str/replace p #"approx\s*" ""))
      (re-matches #"-?\d+" p)                   (parse-long p)
      (re-matches #"-?\.?\d[\d.e+-]*" p)        (parse-double p)
      (#{"see notes" "numberOfChannels"} p)     :see-notes
      :else                                     p)))

(defn- macros [lines]
  (into {}
        (keep (fn [line]
                (when-let [[_ k v] (re-matches #"\s*([a-z-]+):\s*(.*)" line)]
                  (when-not (#{"path" "macros"} k)
                    (let [notes? (str/ends-with? k "notes")
                          v      (if notes? (plain v) (macro-value v))]
                      (when-not (= "" v) [(keyword k) v]))))))
        lines))

(def ^:private heading #"^<h[34] interface[^>]*?(?:lt=\"(\w+)\"|id=\"(\w+)\")")

(defn tables
  "One pass over the source lines, carrying the interface and the member the
   next block belongs to. {iface {:io {..} :params {member {..}} :doc {member s}}}"
  [bs]
  (loop [[l & more] (str/split-lines bs), iface nil, dfn-for nil, member nil, acc {}]
    (if (nil? l)
      acc
      (let [[h lt id]  (re-find heading l)
            [dl? dl-type dl-for] (re-find #"<dl dfn-type=\"?([\w-]+)\"? dfn-for=\"(\w+)\"" l)
            dfn        (second (re-find #"^\s*:\s*<dfn>(\w+)(?:\([^)]*\))?</dfn>" l))]
        (cond
          (re-find #"<pre class=include>" l)
          (let [[block tail] (split-with #(not (re-find #"</pre>" %)) more)
                path (some #(second (re-find #"path:\s*(\S+)" %)) block)
                m    (macros block)]
            (recur (rest tail) iface dfn-for member
                   (case path
                     "audionode.include"         (assoc-in acc [iface :io] m)
                     "audionode-noinput.include" (assoc-in acc [iface :io] (assoc m :noi 0))
                     "audioparam.include"        (assoc-in acc [dfn-for :params member] m)
                     acc)))

          h   (recur more (or lt id) nil nil acc)
          dl? (recur more iface (when (#{"attribute" "method" "dict-member"} dl-type) dl-for) nil acc)

          (and dfn dfn-for)
          (let [doc (->> more
                         (drop-while #(re-find #"^\s*::\s*$" %))
                         (take-while #(not (re-find #"^\s*$|<pre" %)))
                         (str/join " ")
                         (#(str/replace % #"^\s*::" ""))
                         plain first-sentence)]
            (recur more iface dfn-for dfn (assoc-in acc [dfn-for :doc dfn] doc)))

          :else (recur more iface dfn-for member acc))))))

(def ^:private error-names
  #"\{\{(IndexSizeError|InvalidStateError|NotSupportedError|RangeError|InvalidAccessError|TypeError|NotAllowedError|SyntaxError)\}\}")

(defn throw-sites
  "{iface [sentence ...]}: every sentence of an interface's section (its
   dictionaries included) that names an exception. The edge-case checklist."
  [bs]
  (let [sections (rest (str/split bs #"(?m)(?=^<h[34] interface)"))]
    (into {}
          (for [sec sections
                :let [[_ lt id] (re-find heading sec)
                      sentences (->> (str/split (str/replace sec #"\s+" " ") #"(?<=\.)\s+(?=[A-Z<{])")
                                     (filter #(re-find error-names %))
                                     (map plain)
                                     distinct vec)]
                :when (seq sentences)]
            [(or lt id) sentences]))))

;; ---- browser support ---------------------------------------------------------

(def engines [:chrome :firefox :safari])

(defn support
  "The engines (of chrome, firefox, safari) that ship a BCD entry."
  [bcd path]
  (let [s (get-in bcd (concat path ["__compat" "support"]))]
    (into (sorted-set)
          (filter (fn [e] (let [x (get s (name e))
                                v (get (if (sequential? x) (first x) x) "version_added")]
                            (and v (not= false v)))))
          engines)))

;; ---- the model ---------------------------------------------------------------

(def ^:private abstract-nodes #{"AudioNode" "AudioScheduledSourceNode"})

(defn- ancestry [idx nm]
  (take-while some? (iterate #(get-in idx [[:interface %] :inherits]) nm)))

(defn widget
  "How a member reaches a node shell, decided from its IDL type alone."
  [enums {:keys [type readonly?]}]
  (let [t (str/replace type #"\s*\?$" "")]
    (cond
      (= t "AudioParam")               :param
      (= t "EventHandler")             :event
      readonly?                        :readout
      (contains? enums t)              :enum
      (= t "boolean")                  :bool
      (re-matches #"(?:unrestricted\s+|unsigned\s+)?(?:float|double|short|long(?:\s+long)?)" t) :number
      :else                            :object)))

(defn- bcd-key
  "BCD files event handlers as `ended_event`, not `onended`."
  [{:keys [name type]}]
  (if (= type "EventHandler") (str (subs name 2) "_event") name))

(defn- member-record [ctx iface {:keys [name kind type args] :as m}]
  (let [{:keys [enums tbl bcd]} ctx
        from (:from m)
        param (or (get-in tbl [iface :params name]) (get-in tbl [from :params name]))]
    (cond-> {:name (keyword name) :kind kind :from from
             :doc (or (get-in tbl [iface :doc name]) (get-in tbl [from :doc name]))
             :support (support bcd [from (bcd-key m)])}
      type             (assoc :type type)
      (= :attribute kind) (assoc :widget (widget enums m) :readonly? (:readonly? m))
      (enums type)     (assoc :enum (enums type))
      args             (assoc :args (mapv #(update % :name keyword) args))
      param            (merge (dissoc param :rate-notes)
                              {:rate-fixed? (boolean (:rate-notes param))}))))

(defn node-record
  "One concrete AudioNode: its own members first, then inherited ones (the most
   derived declaration wins), then constructor-only options. AudioNode's own
   wiring members (connect, context, channel triple) are the engine's concern
   and stay out."
  [ctx nm]
  (let [{:keys [idx tbl]} ctx
        chain   (take-while #(not= "AudioNode" %) (ancestry idx nm))
        own     (get-in idx [[:interface nm] :members])
        ctor    (some #(when (= :constructor (:kind %)) %) own)
        options (some #(when (re-find #"Options$" (:type %)) (:type %)) (:args ctor))
        dict    (->> (ancestry idx options)
                     (remove #{"AudioNodeOptions"})
                     (mapcat #(get-in idx [[:dictionary %] :members])))
        dflt    (into {} (keep #(when (contains? % :default) [(:name %) (:default %)])) dict)
        members (->> chain
                     (mapcat (fn [i] (map #(assoc % :from i) (get-in idx [[:interface i] :members]))))
                     (filter (comp #{:attribute :method} :kind))
                     (reduce (fn [acc m] (if (some #(= (:name m) (:name %)) acc) acc (conj acc m))) []))
        writable (into #{} (comp (filter #(= :attribute (:kind %)))
                                 (remove #(and (:readonly? %) (not= "AudioParam" (:type %))))
                                 (map :name))
                       members)
        records (mapv (fn [m]
                        (let [r (member-record ctx nm m)]
                          (cond-> r
                            (and (not (contains? r :default)) (contains? dflt (:name m)))
                            (assoc :default (get dflt (:name m))))))
                      members)
        construct (for [{:keys [name type] :as o} dict
                        :when (not (writable name))]
                    (cond-> {:name (keyword name) :kind :option :type type :from options
                             :widget (widget (:enums ctx) {:type type :readonly? false})
                             :construct? true
                             :doc (get-in tbl [options :doc name])}
                      (contains? o :default) (assoc :default (:default o))
                      (:required? o)         (assoc :required? true)))]
    {:inherits (get-in idx [[:interface nm] :inherits])
     :io       (get-in tbl [nm :io])
     :options  options
     :support  (support (:bcd ctx) [nm])
     :members  (into records construct)}))

(defn model
  "The whole model: concrete nodes, the surfaces every node shares (AudioNode:
   wiring and the channel triple; AudioParam: value, automationRate and the
   automation methods), the AudioListener's params, the enums and the
   throw-site checklist."
  [bs bcd sources]
  (let [idx   (idl-index bs)
        enums (into (sorted-map) (for [[[k nm] d] idx :when (= k :enum)] [nm (:values d)]))
        ctx   {:idx idx :tbl (tables bs) :enums enums :bcd bcd}
        nodes (sort (for [[[k nm] _] idx
                          :when (and (= k :interface) (not (abstract-nodes nm))
                                     (some #{"AudioNode"} (ancestry idx nm)))]
                      nm))
        iface (fn [nm] {:members (->> (get-in idx [[:interface nm] :members])
                                      (filter (comp #{:attribute :method} :kind))
                                      (reduce (fn [acc m] (if (some #(= (:name m) (:name %)) acc) acc (conj acc m))) [])
                                      (mapv #(member-record ctx nm (assoc % :from nm))))})
        throws (throw-sites bs)]
    {:source      sources
     :nodes       (into (sorted-map) (for [nm nodes] [nm (assoc (node-record ctx nm) :throws (get throws nm []))]))
     :audio-node  (assoc (iface "AudioNode") :throws (get throws "AudioNode" []))
     :audio-param (assoc (iface "AudioParam") :throws (get throws "AudioParam" []))
     :listener    (iface "AudioListener")
     :enums       enums}))

;; ---- I/O ---------------------------------------------------------------------

(def sources-path "bb/webaudio-sources.edn")
(def out-path "resources/blzr/engine/webaudio.edn")

(defn- fetch!
  "Pinned sources into .cache/, fetched once."
  [{:keys [spec bcd]}]
  (let [spec-dir (fs/path ".cache" (str "web-audio-api-" (:sha spec)))
        bcd-dir  (fs/path ".cache" (str "bcd-" (:version bcd)))]
    (when-not (fs/exists? spec-dir)
      (shell "git" "clone" "--quiet" (:repo spec) (str spec-dir))
      (shell {:dir (str spec-dir)} "git" "checkout" "--quiet" (:sha spec)))
    (when-not (fs/exists? bcd-dir)
      (fs/create-dirs bcd-dir)
      (shell {:dir (str bcd-dir)} "npm" "pack" "--silent" (str (:package bcd) "@" (:version bcd)))
      (shell {:dir (str bcd-dir)} "sh" "-c" "tar -xzf *.tgz"))
    {:bs  (slurp (str (fs/path spec-dir "index.bs")))
     :bcd (get (json/parse-string (slurp (str (fs/path bcd-dir "package" "data.json")))) "api")}))

(defn -main [& _]
  (let [sources (edn/read-string (slurp sources-path))
        {:keys [bs bcd]} (fetch! sources)
        m (model bs bcd sources)]
    (spit out-path
          (str ";; Generated by `bb webaudio:extract` from the sources in " sources-path ". Do not edit.\n"
               (binding [*print-namespace-maps* false] (with-out-str (pp/pprint m)))))
    (println (str "Wrote " out-path ": " (count (:nodes m)) " nodes, "
                  (count (filter #(= :param (:widget %)) (mapcat :members (vals (:nodes m))))) " AudioParams"))))
