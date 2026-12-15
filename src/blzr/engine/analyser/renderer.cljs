(ns blzr.engine.analyser.renderer
  "Imperative canvas-2D consumer of render-plan data.

   Sole owner of canvas mutation. Each layer kind has a small
   draw-* fn — the renderer just dispatches on `:kind`. All
   geometry and text content arrives pre-computed in the plan
   (see blzr.engine.analyser.render-plan/build); this layer translates
   plan → canvas API calls and nothing else.

   Tested via a recording canvas stub — renderer correctness is
   asserted as a sequence of API calls, not pixels.")

(def default-style
  "Colors and stroke widths `draw!` uses when the caller passes no style.
   `:background` nil clears the canvas to transparent instead of filling it;
   `:glow` set strokes a wide translucent pass under the trace."
  {:background "#000"
   :grid       "#222"
   :trace      "#8f0"
   :glow       nil
   :spectrum   "#09c"
   :peak-hold  "#fc0"
   :label      "rgba(200,200,200,0.7)"})

(def ^:private trace-width     1.5)
(def ^:private glow-width      4.0)
(def ^:private glow-alpha      0.3)
(def ^:private peak-hold-width 1.0)
(def ^:private axis-label-font "10px monospace")

(defn- clear! [ctx w h background]
  (if background
    (do (set! (.-fillStyle ctx) background)
        (.fillRect ctx 0 0 w h))
    (.clearRect ctx 0 0 w h)))

(defn- draw-grid! [ctx w h v-divs h-divs color]
  (set! (.-strokeStyle ctx) color)
  (set! (.-lineWidth ctx) 1)
  (.beginPath ctx)
  (dotimes [i (inc v-divs)]
    (let [x (* (/ w v-divs) i)]
      (.moveTo ctx x 0)
      (.lineTo ctx x h)))
  (dotimes [i (inc h-divs)]
    (let [y (* (/ h h-divs) i)]
      (.moveTo ctx 0 y)
      (.lineTo ctx w y)))
  (.stroke ctx))

(defn- stroke-polyline! [ctx points color width]
  (set! (.-strokeStyle ctx) color)
  (set! (.-lineWidth ctx) width)
  (.beginPath ctx)
  (let [[x0 y0] (first points)]
    (.moveTo ctx x0 y0))
  (doseq [[x y] (rest points)]
    (.lineTo ctx x y))
  (.stroke ctx))

(defn- draw-trace! [ctx points {:keys [trace glow]}]
  (when (seq points)
    (when glow
      (set! (.-globalAlpha ctx) glow-alpha)
      (stroke-polyline! ctx points glow glow-width)
      (set! (.-globalAlpha ctx) 1.0))
    (stroke-polyline! ctx points trace trace-width)))

(defn- draw-spectrum!
  ([ctx bars color] (draw-spectrum! ctx bars color 1.0))
  ([ctx bars color alpha]
   (when (seq bars)
     (when (< alpha 1.0)
       (set! (.-globalAlpha ctx) alpha))
     (set! (.-fillStyle ctx) color)
     (doseq [[x y bw bh] bars]
       (.fillRect ctx x y bw bh))
     (when (< alpha 1.0)
       (set! (.-globalAlpha ctx) 1.0)))))

(defn- draw-axis-labels! [ctx h freq-labels color]
  (when (seq freq-labels)
    (set! (.-fillStyle ctx) color)
    (set! (.-font ctx) axis-label-font)
    (set! (.-textBaseline ctx) "bottom")
    (set! (.-textAlign ctx) "center")
    (let [y (- h 2)]
      (doseq [{:keys [px-x label]} freq-labels]
        (.fillText ctx label px-x y)))))

(defn- draw-peak-spectrum! [ctx bars color]
  (when (seq bars)
    (set! (.-strokeStyle ctx) color)
    (set! (.-lineWidth ctx) peak-hold-width)
    (.beginPath ctx)
    (let [[x0 y0 bw0 _] (first bars)]
      (.moveTo ctx (+ x0 (/ bw0 2.0)) y0))
    (doseq [[x y bw _] (rest bars)]
      (.lineTo ctx (+ x (/ bw 2.0)) y))
    (.stroke ctx)))

(def default-channel-colors
  ["#8f0" "#38bdf8" "#f59e0b" "#e879f9"])

(defn- trace-style-for-channel [style ch]
  (if (and ch (pos? ch))
    (let [palette (or (:channel-colors style) default-channel-colors)
          c       (nth palette (mod ch (count palette)))]
      {:trace c :glow (when (:glow style) c)})
    style))

(defn- spectrum-style-for-channel [style ch]
  (if (and ch (pos? ch))
    (let [palette (or (:channel-colors style) default-channel-colors)]
      [(nth palette (mod ch (count palette))) 0.55])
    [(:spectrum style) 1.0]))

(defn draw!
  ([ctx plan] (draw! ctx plan nil))
  ([ctx {:keys [viewport layers]} style]
   (let [{:keys [w h dpr]} viewport
         dpr   (or dpr 1.0)
         style (merge default-style style)]
     (.setTransform ctx dpr 0 0 dpr 0 0)
     (clear! ctx w h (:background style))
     (doseq [{:keys [kind] :as layer} layers]
       (case kind
         :grid          (draw-grid! ctx w h (:v-divs layer) (:h-divs layer) (:grid style))
         :trace         (draw-trace! ctx (:points layer) (trace-style-for-channel style (:channel layer)))
         :spectrum      (let [[c a] (spectrum-style-for-channel style (:channel layer))]
                          (draw-spectrum! ctx (:bars layer) c a))
         :peak-spectrum (draw-peak-spectrum! ctx (:bars layer) (:peak-hold style))
         :axis-labels   (draw-axis-labels! ctx h (:freq-labels layer) (:label style))
         :harmonics     nil
         :cursors       nil
         :readout       nil
         nil)))))
