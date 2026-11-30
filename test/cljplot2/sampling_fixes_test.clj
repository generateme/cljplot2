(ns cljplot2.sampling-fixes-test
  "Tests of two sampling fixes: `chart/function` cuts decided by refining a jump with the function (an asymptote or a step cuts, a steep continuous stretch joins, every point of a piece a sample), and `chart/field` blends kept within their grid values (no transparent pixels on a plateau at the colour range's ends)."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure2d.color :as c]
            [fastmath.core :as m]
            [fastmath.random :as r]
            [cljplot2.core :as plot]
            [cljplot2.chart :as chart]
            [cljplot2.chart.function :as function]
            [cljplot2.data.field :as field]
            [cljplot2.layout.grid :as grid]
            [cljplot2.scale.position :as scale])
  (:import [java.awt.image BufferedImage]
           [java.time Duration LocalDateTime]))

(set! *warn-on-reflection* true)
(set! *unchecked-math* :warn-on-boxed)

(def ^:private size {:width 700 :height 400})

(def ^:private cut-pieces @#'function/cut-pieces)
(def ^:private f-sampling @#'function/f-sampling)
(def ^:private parametric-sampling @#'function/parametric-sampling)

(def ^:private ^:const tolerance-px 0.015625)

(defn- sampling-of
  "Gives a sampling map of `point-at` over the positions `positions` with the tolerance `tolerance`."
  [point-at positions tolerance]
  (let [ps (vec positions)]
    {:positions ps :points (mapv point-at ps) :point-at point-at :tolerance tolerance}))

(defn- on-graph?
  "Tests whether every finite point of `pieces` is `point-at` of its position - the coordinate `k` (0 - x, 1 - y)."
  [point-at k pieces]
  (every? (fn [p] (= p (point-at (p k)))) (apply concat pieces)))

(defn- panel-of
  "Gives the built plot `p`'s panel: `:scales`, `:box` (`:x :y :w :h`) and `:x-of` (the inverse x scale)."
  [p]
  (let [b (plot/build p size)
        scales (:finalized-scales b)]
    {:scales scales :box (grid/item-box (:layout b) :panel) :x-of (scale/inverse-fn (:x scales))}))

(defn- f-pieces
  "Gives the pieces `chart/function` draws for `f` over `domain` in the plot `p`, with its sampling and panel (see [[panel-of]])."
  [f domain p]
  (let [{:keys [scales box] :as panel} (panel-of p)
        sampling (f-sampling f domain nil scales)]
    (assoc panel :sampling sampling :pieces (cut-pieces sampling (double (:w box)) (double (:h box))))))

;; function cuts

(defn- rise-then-floor
  "The repro's curve: a rise up to x = 3, a floor far below on [3, 3.05), then flat at 0.001."
  ^double [^double x]
  (cond (m/< x 3.0) (m/+ 1.0e-3 (m/* 0.05 (m/- x 2.0)))
        (m/< x 3.05) 1.0e-17
        :else 1.0e-3))

(defn- linear-floor
  "The repro's linear case: [[rise-then-floor]] with a floor of -1e6 on [3, 3.05)."
  ^double [^double x]
  (if (and (m/>= x 3.0) (m/< x 3.05)) -1.0e6 (rise-then-floor x)))

(deftest repro-step-test
  (doseq [[label f scales flip] [["log" rise-then-floor {:y {:kind :log :domain [1.0e-4 1.0]}} false]
                                 ["linear" linear-floor {:y {:domain [0 0.06]}} false]
                                 ["log, flipped" rise-then-floor {:y {:kind :log :domain [1.0e-4 1.0]}} true]]]
    (testing (str label ": a step cuts with a gap, every point a sample")
      (let [k (if flip 1 0)
            {:keys [pieces sampling x-of box scales]} (f-pieces f [2 4] (cond-> {:charts [(chart/function {:f f :domain [2 4]})] :scales scales}
                                                                          flip (assoc :flip true)))
            [rise floor flat] pieces
            px-of (scale/forward-fn (:x scales))
            px305 (double (px-of 3.05))
            across (fn [p] (p (- 1 k)))]
        (is (= 3 (count pieces)) "rise, floor, flat")
        (is (on-graph? (:point-at sampling) k pieces) "no invented segment")
        (is (< 2.999 (double (x-of ((peek rise) k))) 3.0) "the rise ends at the step")
        (is (<= 0.0 (double (across (peek rise))) (double (if flip (:w box) (:h box)))) "inside the panel - no invented segment out of it")
        (is (<= (m/abs (m/- (double ((first flat) k)) px305)) tolerance-px) "the flat part starts at x = 3.05, within the tolerance")
        (is (<= 3.0 (double (x-of ((first floor) k)))) "the floor from x = 3")
        (is (< (double (x-of ((peek floor) k))) 3.05) "to x = 3.05")))))

(deftest cut-pieces-test
  (let [panel 100.0]
    (testing "an asymptote: each piece ends beyond the panel, on the curve"
      (let [point-at (fn [^double x] [x (m/+ 50.0 (m// 40.0 (m/- x 2.5)))])
            pieces (cut-pieces (sampling-of point-at (range 6.0) tolerance-px) panel panel)]
        (is (= 2 (count pieces)))
        (is (neg? (double (second (peek (first pieces))))) "left of the asymptote: above the panel")
        (is (> (double (second (first (second pieces)))) panel) "right of it: below")
        (is (on-graph? point-at 0 pieces))))
    (testing "a step: the pieces end at the step, inside the panel"
      (let [point-at (fn [^double x] [x (if (m/< x 3.3) 90.0 -400.0)])
            pieces (cut-pieces (sampling-of point-at (range 8.0) tolerance-px) panel panel)
            [x y] (peek (first pieces))]
        (is (= 2 (count pieces)))
        (is (< (- 3.3 tolerance-px) (double x) 3.3))
        (is (= 90.0 y))
        (is (on-graph? point-at 0 pieces))))
    (testing "two jumps in one sample interval: both halves refined, two cuts"
      (let [point-at (fn [^double x] [x (cond (m/< x 3.4) 90.0 (m/< x 3.6) 1.0e4 :else -20.0)])
            pieces (cut-pieces (sampling-of point-at (range 8.0) tolerance-px) panel panel)]
        (is (= 3 (count pieces)))
        (is (< (- 3.4 tolerance-px) (double (first (peek (first pieces)))) 3.4))
        (is (<= 3.6 (double (ffirst (peek pieces))) (+ 3.6 tolerance-px)))
        (is (on-graph? point-at 0 pieces))))
    (testing "a steep continuous stretch joins through refined samples"
      (let [point-at (fn [^double x] [x (m/+ 50.0 (m/* 200.0 (m/tanh (m/* 10.0 (m/- x 3.3)))))])
            pieces (cut-pieces (sampling-of point-at (range 8.0) tolerance-px) panel panel)]
        (is (= 1 (count pieces)))
        (is (> (count (first pieces)) 8) "refined samples added")
        (is (apply < (map first (first pieces))) "in sampling order")
        (is (on-graph? point-at 0 pieces))))
    (testing "no jump: the points as sampled"
      (let [point-at (fn [^double x] [x (m/* 10.0 x)])
            s (sampling-of point-at (range 8.0) tolerance-px)]
        (is (= [(:points s)] (cut-pieces s panel panel)))))
    (testing "two points beyond the same edge never jump"
      (let [point-at (fn [^double x] [x (if (m/< x 3.5) 500.0 5000.0)])
            calls (atom 0)
            counted (fn [x] (swap! calls inc) (point-at x))
            s (sampling-of counted (range 8.0) tolerance-px)]
        (reset! calls 0)
        (is (= 1 (count (cut-pieces s panel panel))))
        (is (zero? (long @calls)) "nothing refined")))
    (testing "a NaN inside a jump stops refining and cuts there; no NaN point added"
      (let [point-at (fn [^double x] [x (cond (m/< x 3.2) 90.0 (m/< x 3.4) ##NaN :else -400.0)])
            pieces (cut-pieces (sampling-of point-at (range 8.0) tolerance-px) panel panel)]
        (is (= 2 (count pieces)))
        (is (not-any? (fn [[_ y]] (m/nan? (double y))) (apply concat pieces)))))
    (testing "a NaN sample at the top level is no jump: nothing refined, the point kept (it breaks the curve later)"
      (let [calls (atom 0)
            point-at (fn [^double x] (swap! calls inc) [x (if (m/< x 3.5) 90.0 ##NaN)])
            s (sampling-of point-at (range 8.0) tolerance-px)]
        (reset! calls 0)
        (is (= [(:points s)] (cut-pieces s panel panel)))
        (is (zero? (long @calls)))))
    (testing "refinement stops at max-refine-samples per jump; the stop is a cut, no piece empty"
      (let [calls (atom 0)
            point-at (fn [^double x] (swap! calls inc) [x (m/* 1.0e4 (m/sin (m/* 1.0e6 x)))])
            s (sampling-of point-at (range 8.0) 1.0e-12)
            _ (reset! calls 0)
            pieces (cut-pieces s panel panel)]
        (is (< 0 (long @calls) (inc (* 7 256))))
        (is (>= (count pieces) 2))
        (is (every? seq pieces))
        (is (on-graph? point-at 0 pieces))))
    (testing "no points: no pieces"
      (is (= [] (cut-pieces {:positions [] :points [] :point-at identity :tolerance 1.0} panel panel)))
      (is (= [] (cut-pieces nil panel panel))))))

(defn- image
  "Gives the plot `p` rendered at the test size."
  ^BufferedImage [p]
  (plot/render-image p size))

(defn- pixel-at
  "Gives the RGB vector of the image `img` at the data point `[x y]` of the panel `panel` (see [[panel-of]])."
  [^BufferedImage img {:keys [scales box]} [x y]]
  (let [px (m/+ (double (:x box)) (double ((scale/forward-fn (:x scales)) x)))
        py (m/+ (double (:y box)) (double ((scale/forward-fn (:y scales)) y)))
        col (java.awt.Color. (.getRGB img (int px) (int py)))]
    [(.getRed col) (.getGreen col) (.getBlue col)]))

(defn- step-down
  "1 below x = 3 and from x = 3.5 on, -1e6 between."
  ^double [^double x]
  (if (and (m/>= x 3.0) (m/< x 3.5)) -1.0e6 1.0))

(deftest function-render-test
  (testing "tan keeps reaching the panel edges, also with 5 samples and flipped"
    (doseq [[opts flip] [[{} false] [{:sample-step {:count 5}} false] [{} true]]]
      (let [{:keys [scales box]} (panel-of (cond-> {:charts [(chart/function (merge {:f m/tan :domain [0 3] :y-limits [-5 5]} opts))]} flip (assoc :flip true)))
            pieces (cut-pieces (f-sampling m/tan [0 3] (:sample-step opts) scales) (double (:w box)) (double (:h box)))
            k (if flip 0 1)
            extent (double (if flip (:w box) (:h box)))
            out? (fn [p] (let [v (double (p k))] (or (neg? v) (> v extent))))]
        (is (= 2 (count pieces)) (str opts flip))
        (is (out? (peek (first pieces))) "up to beyond an edge")
        (is (out? (first (second pieces))) "from beyond the other"))))
  (testing ":fill at a step leaves no area inside the step"
    (let [p {:charts [(chart/function {:f step-down :domain [2 4] :fill [0 0 255 255] :color [255 0 0]})] :scales {:y {:domain [0 2]}}}
          panel (panel-of p)
          img (image p)]
      (is (not= [0 0 255] (pixel-at img panel [3.25 0.5])))
      (is (= [0 0 255] (pixel-at img panel [2.5 0.5])))
      (is (= [0 0 255] (pixel-at img panel [3.75 0.5])))))
  (testing "a log x and a temporal x step cut at the step"
    (let [{:keys [pieces x-of]} (f-pieces (fn [^double x] (if (m/< x 30.0) 1.0 -1.0e6)) [1 1000]
                                          {:charts [(chart/function {:f (fn [^double x] (if (m/< x 30.0) 1.0 -1.0e6)) :domain [1 1000]})]
                                           :scales {:x {:kind :log} :y {:domain [0 2]}}})]
      (is (= 2 (count pieces)))
      (is (< 29.99 (double (x-of (first (peek (first pieces))))) 30.0)))
    (let [t0 (LocalDateTime/of 2020 1 1 0 0) t1 (LocalDateTime/of 2020 2 1 0 0) step (LocalDateTime/of 2020 1 15 12 0)
          f (fn [^LocalDateTime t] (if (.isBefore t step) 1.0 -1.0e6))
          {:keys [pieces x-of]} (f-pieces f [t0 t1] {:charts [(chart/function {:f f :domain [t0 t1]})] :scales {:y {:domain [0 2]}}})
          ^LocalDateTime end (x-of (first (peek (first pieces))))]
      (is (= 2 (count pieces)))
      (is (<= 0 (.getSeconds (Duration/between end step)) 120) "within the tolerance before the step")))
  (testing "jumps at the first and the last sample interval"
    (let [f (fn [^double x] (cond (m/< x 2.001) -1.0e6 (m/> x 3.999) 1.0e6 :else 1.0))
          {:keys [pieces x-of]} (f-pieces f [2 4] {:charts [(chart/function {:f f :domain [2 4]})] :scales {:y {:domain [0 2]}}})
          middle (second pieces)]
      (is (= 3 (count pieces)))
      (is (< 2.001 (double (x-of (first (first middle)))) 2.002))
      (is (< 3.998 (double (x-of (first (peek middle)))) 3.999))))
  (testing "a steep continuous curve in a plot is one piece"
    (let [f (fn [^double x] (m/* 1.0e3 (m/tanh (m/* 10.0 (m/- x 3.0)))))
          {:keys [pieces]} (f-pieces f [2 4] {:charts [(chart/function {:f f :domain [2 4]})] :scales {:y {:domain [-2 2]}}})]
      (is (= 1 (count pieces)))))
  (testing "parametric steps in x and in y cut at the step; a parametric tan reaches the edges"
    (doseq [[f scales k] [[(fn [^double t] [(if (m/< t 0.5) t (m/+ t 100.0)) t]) {:x {:domain [0 1.2]}} 0]
                          [(fn [^double t] [t (if (m/< t 0.5) t (m/+ t 100.0))]) {:y {:domain [0 1.2]}} 1]]]
      (let [{:keys [scales box]} (panel-of {:charts [(chart/function {:parametric f :t [0 1]})] :scales scales})
            pieces (cut-pieces (parametric-sampling f [0 1] nil scales) (double (:w box)) (double (:h box)))]
        (is (= 2 (count pieces)))
        (is (<= 0.0 (double ((peek (first pieces)) k)) (double (if (m/zero? (long k)) (:w box) (:h box)))) "the first piece ends inside the panel")))
    (let [f (fn [^double t] [(m/cos t) (m/tan t)])
          {:keys [scales box]} (panel-of {:charts [(chart/function {:parametric f :t [0 3] :y-limits [-5 5]})]})
          pieces (cut-pieces (parametric-sampling f [0 3] nil scales) (double (:w box)) (double (:h box)))
          out? (fn [[_ y]] (or (neg? (double y)) (> (double y) (double (:h box)))))]
      (is (= 2 (count pieces)))
      (is (out? (peek (first pieces))))
      (is (out? (first (second pieces))))))
  (testing "a function that throws inside a jump's interval propagates out of the refinement"
    (let [f (fn [^double x] (cond (m/< x 3.0) 1.0 (m/< x 3.0001) (throw (ArithmeticException. "inner")) :else -1.0e6))]
      (is (thrown? ArithmeticException (image {:charts [(chart/function {:f f :domain [2 4]})] :scales {:y {:domain [0 2]}}}))))))

;; field blends

(defn- grid-of
  "Gives a 2 x 2 grid over the unit square with the four values `vs` (row by row)."
  [vs]
  {:xs (double-array [0.0 1.0]) :ys (double-array [0.0 1.0]) :nx 2 :ny 2 :values (double-array vs)
   :transforms [{:forward identity} {:forward identity}]})

(deftest grid-value-test
  (let [rng (r/rng :mersenne 7)
        blends (fn [g] (repeatedly 10000 #(field/grid-value g (r/drandom rng) (r/drandom rng))))]
    (testing "equal corners give the value exactly, at any fraction"
      (doseq [v [0.8221630104757653 0.3 1.0 -2.5]]
        (is (every? #(= v %) (blends (grid-of [v v v v]))))))
    (testing "near-equal corners stay within their range (the old blend left it)"
      (let [a 0.8221630104757653
            b (Math/nextUp a)]
        (is (every? #(<= a (double %) b) (blends (grid-of [a a a b]))))))
    (testing "mixed corners stay within their range; corners exact"
      (let [g (grid-of [0.1 0.7 0.3 0.9])]
        (is (every? #(<= 0.1 (double %) 0.9) (blends g)))
        (is (= 0.1 (field/grid-value g 0.0 0.0)))
        (is (= 0.9 (field/grid-value g 1.0 1.0)))))
    (testing "a NaN corner gives NaN; outside the grid NaN"
      (is (m/nan? (field/grid-value (grid-of [0.1 ##NaN 0.3 0.9]) 0.5 0.5)))
      (is (m/nan? (field/grid-value (grid-of [0.1 0.2 0.3 0.9]) 1.5 0.5))))))

(def ^:private blue-range
  "A colour range without red or green, so the magenta panel fill shows as red through any field pixel."
  (fn [^double t] (c/color 0 0 (m/* 255.0 t))))

(defn- field-plot
  "Gives a field plot of `f` over [-2, 2]² with options `opts` and colour scale `color-scale`, on a magenta panel fill."
  [f opts color-scale]
  {:charts [(chart/field (merge {:f f :domain {:x [-2 2] :y [-2 2]}} opts))]
   :scales {:color (merge {:range blue-range} color-scale)}
   :theme {:panel {:fill [255 0 255]}}})

(defn- magenta-shares
  "Gives the panel pixels of a field plot showing the magenta fill (red above 30), split by the data point's distance from the origin: `{true count-beyond false count-within}` of the radius `radius`, with the totals under `:all`."
  [p ^double radius]
  (let [{:keys [scales box]} (panel-of p)
        img (image p)
        inv-x (scale/inverse-fn (:x scales))
        inv-y (scale/inverse-fn (:y scales))
        x0 (long (m/ceil (double (:x box))))
        y0 (long (m/ceil (double (:y box))))
        pixels (for [i (range x0 (long (m/floor (m/+ (double (:x box)) (double (:w box))))))
                     j (range y0 (long (m/floor (m/+ (double (:y box)) (double (:h box))))))
                     :let [beyond? (m/> (m/hypot (double (inv-x (m/- (double i) (double (:x box)))))
                                                 (double (inv-y (m/- (double j) (double (:y box))))))
                                        radius)
                           magenta? (m/> (.getRed (java.awt.Color. (.getRGB ^BufferedImage img (int i) (int j)))) 30)]]
                 [beyond? magenta?])]
    {:magenta (frequencies (map first (filter second pixels))) :all (frequencies (map first pixels))}))

(defn- plateau-max ^double [[^double x ^double y]] (m/min 0.8221630104757653 (m/hypot x y)))

(deftest plateau-test
  (testing "a plateau at the colour maximum has no transparent pixel, with or without antialiasing"
    (is (empty? (:magenta (magenta-shares (field-plot plateau-max {} {}) 1.0))))
    (is (empty? (:magenta (magenta-shares (field-plot plateau-max {:antialias true} {}) 1.0)))))
  (testing "a plateau at the colour minimum neither"
    (is (empty? (:magenta (magenta-shares (field-plot (fn [[^double x ^double y]] (m/max 0.3 (m/- 2.0 (m/hypot x y)))) {} {}) 1.0)))))
  (testing "an explicit colour domain narrower than the values still drops the values outside it"
    (let [p (field-plot plateau-max {} {:domain [0.0 0.5]})
          outer (magenta-shares p 0.55)
          inner (magenta-shares p 0.45)]
      (is (> (double (get-in outer [:magenta true] 0)) (m/* 0.85 (double (get-in outer [:all true])))) "values above 0.5 transparent")
      (is (zero? (long (get-in inner [:magenta false] 0))) "values within the domain drawn"))))
