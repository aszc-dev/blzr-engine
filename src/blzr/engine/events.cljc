(ns blzr.engine.events
  (:require [clojure.string :as str]))

(defn gate-handle [param]
  (keyword (str (name param) ".gate")))

(defn parse-gate-handle [handle]
  (when handle
    (let [s (name handle)]
      (when (str/ends-with? s ".gate")
        (let [p (subs s 0 (- (count s) 5))]
          (when (seq p)
            (keyword p)))))))

(defn event-input-kind [spec handle]
  (when handle
    (let [h (keyword handle)]
      (or (get (:event-inputs spec) h)
          (when (parse-gate-handle h) :gate)))))

(defn event-output-kind [spec handle]
  (when handle
    (get (:event-outputs spec) (keyword handle))))

(defn event-edge? [node-specs target-type target-handle]
  (boolean (event-input-kind (get node-specs target-type) target-handle)))

(defn compatible? [source-kind target-kind]
  (case source-kind
    :gate    (boolean (#{:gate :trigger} target-kind))
    :trigger (= target-kind :trigger)
    false))

(defn- handle-match? [a b]
  (and a b (= (name a) (name b))))

(defn route-event
  [edges node-specs node-types node-data {:keys [source-id source-handle kind at velocity]}]
  (reduce
   (fn [acc {:keys [target-id target-handle] edge-src :source-id edge-sh :source-handle}]
     (if (and (= edge-src source-id)
              (handle-match? edge-sh source-handle))
       (let [tgt-type (get node-types target-id)
             tgt-spec (get node-specs tgt-type)
             tgt-kind (event-input-kind tgt-spec target-handle)]
         (cond
           (nil? tgt-kind)
           acc

           (and (= tgt-type :sampler)
                (= (keyword target-handle) :trig)
                (#{:trigger :gate-on} kind))
           (conj acc (cond-> {:action :play-sample :id target-id}
                       (some? at) (assoc :at at)))

           :else
           (if-let [param (parse-gate-handle target-handle)]
             (if-let [env (get-in (get node-data target-id) [:automations param])]
               (case kind
                 :gate-on  (conj acc (cond-> {:action :trigger-param :id target-id :param param :env env}
                                       (some? at) (assoc :at at)
                                       (some? velocity) (assoc :velocity velocity)))
                 :gate-off (conj acc (cond-> {:action :release-param :id target-id :param param :env env}
                                       (some? at) (assoc :at at)))
                 acc)
               acc)
             acc)))
       acc))
   []
   edges))
