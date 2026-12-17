(ns blzr.engine.midi.controllers
  "The controllers a MIDI CC node listens to. The first is described by the
   node's own params and comes out of `:value`. Each further one is an entry
   {:handle :value-2 :cc 74 :min 0 :max 1 :curve \"linear\"} of `:controls`.")

(def main-handle :value)

(def defaults {:cc 1 :min 0 :max 1 :curve "linear"})

(def ^:private settings (keys defaults))

(defn further [data]
  (mapv #(update (merge defaults %) :handle keyword) (:controls data)))

(defn all [data]
  (into [(merge defaults (select-keys data settings) {:handle main-handle})]
        (further data)))

(defn find-by-handle [data handle]
  (some #(when (= (keyword handle) (:handle %)) %) (all data)))

(defn handle? [handle]
  (some? (re-matches #"value(-\d+)?" (name handle))))

(defn- handle-number [handle]
  (parse-long (subs (name handle) (count "value-"))))

(defn add
  "The `:controls` of a node with one more controller, {:cc n ...}."
  [data controller]
  (let [number (inc (transduce (map (comp handle-number :handle)) max 1 (further data)))]
    (conj (further data)
          (merge defaults controller {:handle (keyword (str "value-" number))}))))
