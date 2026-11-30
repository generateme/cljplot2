(ns cljplot2.data.field
  "Fields - a value at every point of a 2D domain - sampled on a regular grid for [[cljplot2.chart.field]] (raster)
  and [[cljplot2.chart.contour]] (contour lines).

  Sources ([[source-kind]]):

  * `:points` - mapped `:x`, `:y`: the 2D kernel density estimate of the points (`fastmath.kernel/kernel-density-2d`,
    a product kernel, a bandwidth per axis); options `:kernel` (default `:gaussian`), `:bandwidth` (a number, a
    fastmath selector, `:scott`, or a pair `[hx hy]` of them; default `:nrd` per axis - `MASS::kde2d`, as ggplot2),
    `:binned`; the domain is the points' range widened by `:cut` (default 3) bandwidths on each axis
  * `:gridded` - mapped `:x`, `:y`, `:value` on a full regular lattice (every x with every y, once):
    `fastmath.interpolation` `:interpolation` - `:bilinear` (default), `:bicubic`, `:cubic-2d`; the domain is the
    lattice
  * `:function` - option `:f`, a function of a point `[x y]` (see Points below) returning a number; the domain - option `:domain {:x [lo hi] :y
    [lo hi]}`, else the plot's explicit `:x` / `:y` scale domains

  A grid (see [[sample]]) holds `:n` x values by y values (option `:n`, default 100, or `[nx ny]`) spanning the
  domain end to end; values that aren't finite numbers are `##NaN` (not drawn, not contoured).

  Scales: on a `:log` axis the density is estimated, and every grid sampled, in log10 coordinates (see
  [[cljplot2.scale.position/stat-transform]]) - contours follow the points as the axis shows them, grid points are
  even on screen; the density value is then per log10 unit of that axis.

  Points: every function of a 2D point here (`:f`, `:pixel-color`, [[domain-color]]'s result, the 3D surfaces' `:f`
  / `:fu`, vector fields) receives one argument, a `fastmath.vector.Vec2` - sequential and indexed, so destructuring it as `[x y]`, `nth`, `seq` and fastmath vector functions all work; point-valued results may be any sequential value or array
  (see [[cljplot2.data.rows/as-coordinates]]).

  Functions: options - [[source-options]], [[n-schema]], [[grid-size]]; titles - [[value-title]]; sources - [[source-kind]], [[source-field]], [[density]], [[lattice]], [[lattice-values]], [[function-domain]], [[source-dims]]; grids - [[sample]], [[union-domain]], [[to-data]], [[value-range]], [[grid-value]], [[axis-transforms]], [[check-mapped!]], [[non-finite-counts]], [[panels-without-field]]; complex domain colouring - [[domain-color]]."
  (:require [clojure2d.color :as c]
            [fastmath.complex :as cx]
            [fastmath.core :as m]
            [fastmath.vector :as v]
            [fastmath.interpolation :as interp]
            [fastmath.kernel :as k]
            [cljplot2.data.kde :as kde]
            [cljplot2.data.rows :as data]
            [cljplot2.scale.position :as scale]
            [cljplot2.schema :as schema])
  (:import [fastmath.java Array]
           [fastmath.vector Vec2]))

(set! *warn-on-reflection* true)
(set! *unchecked-math* :warn-on-boxed)

(def ^:private bandwidth-schema
  "Schema of `:bandwidth`: a positive number, a selector keyword, or a pair of them."
  (let [one [:or schema/finite-pos kde/bandwidth-rule-schema [:= :scott]]]
    [:or one [:tuple one one]]))

(def n-schema
  "Schema of `:n`, a grid size: an integer for both axes or a pair `[nx ny]`, each in [2 2000]."
  [:or [:int {:min 2 :max 2000}] [:tuple [:int {:min 2 :max 2000}] [:int {:min 2 :max 2000}]]])

(def source-options
  "Map entries of the field options shared by the field and contour charts."
  (schema/in-fragment
   :field
   [(schema/optional :f {:cljplot2/section :function :description "The field as a function of a point `[x y]` that returns a number, instead of mapped data."
                         :cljplot2/default-doc "None: the field comes from the mapped data."
                         :cljplot2/example '(fn [[x y]] (m/sin (m/* x y))) :cljplot2/example-context {:domain {:x [-2 2] :y [-2 2]}}}
                     schema/function)
    (schema/optional :domain {:cljplot2/section :function :description "The domain over which the chart samples a function field."
                              :cljplot2/default-doc "The plot's explicit `:x` and `:y` scale domains."
                              :cljplot2/example-context {:f '(fn [[x y]] (m/sin (m/* x y))) :domain {:x [-2 2] :y [-2 2]}}}
                     [:map {:closed true}
                      [:x {:description "The x domain `[lo hi]`." :cljplot2/example [-1 1]} [:tuple schema/finite schema/finite]]
                      [:y {:description "The y domain `[lo hi]`." :cljplot2/example [-1 1]} [:tuple schema/finite schema/finite]]])
    (schema/optional :kernel {:cljplot2/section :density :description "The kernel of the 2D density estimate of mapped points."
                              :default :gaussian :cljplot2/other-values "Other fastmath kernels."}
                     kde/kernel-schema)
    (schema/optional :bandwidth {:cljplot2/section :density :description "The bandwidth of the density estimate: how far each point's kernel spreads."
                                 :cljplot2/default-doc "`:nrd` on each axis, as R `MASS::kde2d` and ggplot2."
                                 :cljplot2/example 0.3
                                 :cljplot2/value-meanings {:scott "Scott's rule for two dimensions."}
                                 :cljplot2/other-values "Other fastmath selectors: rule-of-thumb, plug-in and cross-validation variants."
                                 :cljplot2/form-meanings {::schema/finite-pos "A bandwidth in data units on both axes, e.g. `0.3`; in log10 units on a `:log` axis."
                                                          :tuple "A bandwidth for x and one for y, each a number or a selector."}}
                     bandwidth-schema)
    (schema/optional :binned {:cljplot2/section :density :description "Whether the estimate uses binned points, faster for many points."
                               :default false
                               :cljplot2/value-meanings {true "The binned points, an approximation." false "Every point."}}
                     :boolean)
    (schema/optional :cut {:cljplot2/section :density :description "How far the density's domain reaches past the points on each side, in bandwidths."
                           :default 3 :cljplot2/example 0}
                     schema/finite-non-neg)
    (schema/optional :interpolation {:cljplot2/section :grid :description "How the chart interpolates gridded data: mapped `:x`, `:y` and `:value` on a full lattice."
                                     :default :bilinear
                                     :cljplot2/value-meanings {:bilinear "Bilinear within each lattice cell: continuous and fast, with creases at the cell edges."
                                                               :bicubic "Cubic along each axis; smooth."
                                                               :cubic-2d "A smooth 2D cubic spline."}}
                     [:enum :bilinear :bicubic :cubic-2d])
    (schema/optional :n {:cljplot2/section :grid :description "The number of values the chart samples along each axis."
                         :default 100 :cljplot2/example 8
                         :cljplot2/form-meanings {:int "The same count along both axes." :tuple "The counts `[nx ny]` along x and y."}}
                     n-schema)]))

(defn source-kind
  "Gives the source kind of a field chart (see the namespace doc).

  Parameters:

  - `field-options` (map): the chart's options, `:f` read.
  - `mapping` (map): the merged mapping, `:value` read.

  Returns `:function` with option `:f`, `:gridded` with a mapped `:value`, else `:points`.

  See also [[source-field]]."
  [field-options mapping]
  (cond
    (:f field-options) :function
    (some? (:value mapping)) :gridded
    :else :points))

(defn- explicit-bandwidth?
  "Tests whether a `:bandwidth` option gives every axis's bandwidth as a number (no selector to estimate).

  Parameters:

  - `bandwidth`: the option - a number, a selector keyword, a pair of them, or `nil` (the default selector).

  Returns true for a number or a pair of numbers, else false."
  [bandwidth]
  (or (number? bandwidth) (and (sequential? bandwidth) (every? number? bandwidth))))

(def ^:private estimate-error-keys
  "fastmath `:property` of a density error -> the chart option to blame."
  {:kernel :kernel :binned? :binned :bandwidth :bandwidth :bandwidth-options :bandwidth})

(defn density
  "Gives the 2D kernel density estimate of points, estimated in the coordinates of the axis transforms.

  Parameters:

  - `xs`, `ys` (sequences of finite numbers): the points' coordinates, equal counts.
  - `options` (map): `:kernel` (default `:gaussian`), `:bandwidth` (default `:nrd` per axis), `:binned` (default false), `:cut` - bandwidths the domain extends past the points (default 3); see the namespace doc.
  - `[tx ty]`: the axis stat transforms (see [[cljplot2.scale.position/stat-transform]]); points a transform can't place are left out.

  Returns `{:f f :domain [[x0 x1] [y0 y1]]}`: `f` - the density, a function of a point `[x y]` in data units (per log10 unit on a log axis); the domain - the points' transformed range widened by `:cut` bandwidths, in data units. `nil` for one placed point without numeric bandwidths: a selector needs at least 2 points.

  Throws `ex-info {:key :x}` when no point can be placed, and `ex-info` keyed by the option fastmath blames (`:kernel`, `:binned`, else `:bandwidth`) when it can't estimate.

  See also [[source-field]]."
  [xs ys {:keys [kernel bandwidth binned cut]} [tx ty]]
  (let [fx (:forward tx)
        fy (:forward ty)
        pts (filterv data/finite-point?
                     (map (fn [^double x ^double y] [(fx x) (fy y)]) xs ys))
        _ (when (empty? pts)
            (schema/fail! "No points the axis scales can place (e.g. only non-positive values on a log axis)." {:key :x}))]
    (when (or (m/> (count pts) 1) (explicit-bandwidth? bandwidth))
      (let [us (mapv first pts)
            vs (mapv second pts)
            {:keys [kde h]} (try (k/kernel-density-2d (or kernel :gaussian) us vs
                                                      {:bandwidth (or bandwidth :nrd)
                                                       :binned? binned} true)
                                 (catch clojure.lang.ExceptionInfo e
                                   (schema/fail! (str "Density estimation failed: " (ex-message e))
                                                 {:key (get estimate-error-keys (:property (ex-data e)) :bandwidth) :cause (ex-data e)})))
            [^double hx ^double hy] h
            reach (double (if (nil? cut) 3.0 cut))
            widen (fn [ws ^double hw inverse]
                    [(inverse (m/- (v/mn ws) (m/* reach hw)))
                     (inverse (m/+ (v/mx ws) (m/* reach hw)))])]
        {:f (fn [[^double x ^double y]] (kde (fx x) (fy y)))
         :domain [(widen us hx (:inverse tx)) (widen vs hy (:inverse ty))]}))))

(defn lattice-values
  "Gives the values of gridded rows on their full lattice.

  Every distinct x must come with every distinct y exactly once, at least 2 of each; rows with a non-finite x or y are left out.

  Parameters:

  - `rows` (sequence): the data rows.
  - `x-of`, `y-of`, `value-of` (functions): row accessors of x, y and the value.
  - `value-key` (keyword): the option or mapping key errors are keyed by.
  - `extra-of` (function, optional): a row accessor of a second value, kept as read.

  Returns `{:xs [..] :ys [..] :vss [[..] ..]}`: the sorted distinct x and y values (doubles) and per x the values at every y (`##NaN` for a non-finite value); with `extra-of` also `:extras [[..] ..]` - per x the second value at every y.

  Throws `ex-info {:key value-key}` for fewer than 2 distinct x or y values, a repeated or a missing lattice point.

  See also [[lattice]]."
  ([rows x-of y-of value-of value-key] (lattice-values rows x-of y-of value-of value-key nil))
  ([rows x-of y-of value-of value-key extra-of]
   (let [points (->> (map (juxt x-of y-of value-of (or extra-of (constantly nil))) rows)
                     (filterv (fn [[x y]] (and (schema/finite? x) (schema/finite? y)))))
         xs (vec (sort (distinct (map (comp double first) points))))
         ys (vec (sort (distinct (map (comp double second) points))))
         by-point (group-by v/vec2 points)
         value-name (name value-key)]
     (when (or (m/< (count xs) 2) (m/< (count ys) 2))
       (schema/fail! "A gridded field needs at least 2 distinct x and 2 distinct y values." {:key value-key :xs (count xs) :ys (count ys)}))
     (when-let [[point] (first (filter #(m/> (count (val %)) 1) by-point))]
       (schema/fail! (str "A gridded field has one :" value-name " per (x, y); a lattice point repeats.") {:key value-key :value point}))
     (when-let [missing (first (for [x xs y ys :when (not (contains? by-point [x y]))] [x y]))]
       (schema/fail! (str "A gridded field needs a :" value-name " at every (x, y) of its lattice; a point is missing.")
                     {:key value-key :value missing}))
     (let [value (fn [x y] (let [v (nth (first (by-point [x y])) 2)] (if (schema/finite? v) (double v) ##NaN)))
           extra (fn [x y] (nth (first (by-point [x y])) 3))]
       (cond-> {:xs xs :ys ys :vss (mapv (fn [x] (mapv (fn [y] (value x y)) ys)) xs)}
         extra-of (assoc :extras (mapv (fn [x] (mapv (fn [y] (extra x y)) ys)) xs)))))))

(defn lattice
  "Gives the interpolated field of gridded rows.

  Parameters:

  - `rows` (sequence): the data rows on a full lattice (see [[lattice-values]]).
  - `x-of`, `y-of`, `value-of` (functions): row accessors of x, y and the value.
  - `interpolation` (keyword): `:bilinear` (default when `nil`), `:bicubic` or `:cubic-2d` (`fastmath.interpolation`).

  Returns `{:f f :domain [[x0 x1] [y0 y1]]}`: `f` - the interpolation, a function of a point `[x y]`; the domain - the lattice's.

  Throws the errors of [[lattice-values]], keyed `:value`."
  [rows x-of y-of value-of interpolation]
  (let [{:keys [xs ys vss]} (lattice-values rows x-of y-of value-of :value)
        make (case (or interpolation :bilinear) :bilinear interp/bilinear :bicubic interp/bicubic :cubic-2d interp/cubic-2d)
        g (make xs ys vss)]
    {:f (fn [[x y]] (g x y)) :domain [[(first xs) (peek xs)] [(first ys) (peek ys)]]}))

(defn function-domain
  "Gives the domain of a function field.

  Parameters:

  - `domain` (map): the option `{:x [lo hi] :y [lo hi]}`, or `nil`.
  - `plot-scales` (map): the plot's scale specs; the explicit numeric `:domain`s of `:x` and `:y` used when the option lacks an axis - both ends given ([[cljplot2.data.rows/full-domain]]: `[nil nil]` and a partial domain give none, a function has no data to complete it).

  Returns `[[x0 x1] [y0 y1]]` of doubles.

  Throws `ex-info {:key :domain}` when an axis has neither."
  [domain plot-scales]
  (let [explicit (fn [k] (let [d (data/full-domain (get-in plot-scales [k :domain]))] (when (and (m/== 2 (count d)) (every? schema/finite? d)) d)))
        x (or (:x domain) (explicit :x))
        y (or (:y domain) (explicit :y))]
    (when-not (and x y)
      (schema/fail! "A function field needs a :domain {:x [lo hi] :y [lo hi]} (or explicit :x and :y scale domains with both ends)."
                    {:key :domain}))
    [(mapv double x) (mapv double y)]))

(defn grid-size
  "Gives the grid size of the option `:n`.

  Parameters:

  - `n`: an integer for both axes, a pair `[nx ny]`, or `nil` (default 100).

  Returns `[nx ny]` of longs."
  [n]
  (cond
    (nil? n) [100 100]
    (sequential? n) (mapv long n)
    :else [(long n) (long n)]))

(defn union-domain
  "Gives the smallest domain covering several domains.

  Parameters:

  - `domains` (sequence): domains `[[x0 x1] [y0 y1]]`.

  Returns the covering domain `[[x0 x1] [y0 y1]]`; `nil` for no domains."
  [domains]
  (when (seq domains)
    (let [axis (fn [k] [(v/mn (map #(first (nth % k)) domains))
                       (v/mx (map #(second (nth % k)) domains))])]
      [(axis 0) (axis 1)])))

(defn- axis-points
  "Gives equally spaced values along a grid axis.

  Parameters:

  - `lo`, `hi` (doubles): the first and the last value.
  - `n` (long): the number of values.

  Returns a new double array of `n` values from `lo` to `hi` (a zero-width axis: all at `lo`)."
  ^doubles [^double lo ^double hi ^long n]
  (double-array (m/slice-range lo hi n)))

(defn sample
  "Samples a field function on a regular grid.

  Parameters:

  - `f` (function): of a point `Vec2` `[x y]` in data units, returning a number.
  - `[[x0 x1] [y0 y1]]`: the domain, data units.
  - `[nx ny]`: points per axis, evenly spaced in the transformed coordinates.
  - `transforms`: `[tx ty]` - the axis stat transforms (see [[cljplot2.scale.position/stat-transform]]); `nil` or omitted - identity.

  Returns `{:xs :ys :nx :ny :values :transforms [tx ty]}`: `xs`, `ys` - double arrays in transformed coordinates; `values` - a double array row by row (`i + j nx` for `xs[i]`, `ys[j]`), `##NaN` where `f` doesn't return a finite number.

  Exceptions `f` throws propagate.

  See also [[grid-value]], [[value-range]], [[to-data]]."
  ([f domain size] (sample f domain size nil))
  ([f [[^double x0 ^double x1] [^double y0 ^double y1]] [^long nx ^long ny] transforms]
   (let [[tx ty] (or transforms [(scale/stat-transform nil) (scale/stat-transform nil)])
         fx (:forward tx)
         fy (:forward ty)
         ix (:inverse tx)
         iy (:inverse ty)
         ^doubles xs (axis-points (fx x0) (fx x1) nx)
         ^doubles ys (axis-points (fy y0) (fy y1) ny)
         values (double-array (m/long-mult nx ny))]
     (dotimes [j ny]
       (dotimes [i nx]
         (let [v (f (Vec2. (ix (Array/aget xs i)) (iy (Array/aget ys j))))]
           (Array/aset values (m/+ i (m/* j nx)) (if (schema/finite? v) (double v) ##NaN)))))
     {:xs xs :ys ys :nx nx :ny ny :values values :transforms [tx ty]})))

(defn to-data
  "Gives the data-unit point of a point in a grid's transformed coordinates.

  Parameters:

  - `grid` (map): a grid of [[sample]], its `:transforms` used.
  - `[u v]`: the point in transformed coordinates.

  Returns `[x y]` in data units."
  [{[tx ty] :transforms} [^double u ^double v]]
  [((:inverse tx) u) ((:inverse ty) v)])

(defn value-range
  "Gives the range of the values of grids.

  Parameters:

  - `grids` (sequence): grids of [[sample]].

  Returns `[lo hi]` of their non-`NaN` values; `nil` without any."
  [grids]
  (let [vs (for [{:keys [^doubles values]} grids
                 ^long i (range (alength values))
                 :let [v (Array/aget values i)]
                 :when (not (m/nan? v))] v)]
    (when (seq vs) [(v/mn vs) (v/mx vs)])))

(defn- cell-start
  "Gives the index of the grid cell holding a fractional position on an axis.

  Parameters:

  - `t` (double): the position in steps from the first point, non-negative.
  - `n` (long): the axis's number of points, at least 2.

  Returns the index of the first of the two points around `t`; the last cell for `t` at the far end."
  ^long [^double t ^long n]
  (m/long-min (m/long-sub n 2) (long (m/floor t))))

(defn grid-value
  "Gives the bilinear value of a grid at a data point.

  Parameters:

  - `grid` (map): a grid of [[sample]].
  - `x`, `y` (doubles): the point in data units, taken into the grid's coordinates.

  Returns the interpolated value, kept within its four grid values (a floating-point blend may otherwise land a hair outside them, e.g. off a plateau of equal values); `##NaN` outside the grid's domain or next to a `##NaN` value."
  ^double [{:keys [^doubles xs ^doubles ys ^long nx ^long ny ^doubles values] [tx ty] :transforms} ^double x ^double y]
  (let [gx (double ((:forward tx) x))
        gy (double ((:forward ty) y))
        x0 (Array/aget xs 0)
        y0 (Array/aget ys 0)
        nx- (m/long-dec nx)
        ny- (m/long-dec ny)
        sx (m// (m/- (Array/aget xs nx-) x0) nx-)
        sy (m// (m/- (Array/aget ys ny-) y0) ny-)
        steps-x (m// (m/- gx x0) sx)
        steps-y (m// (m/- gy y0) sy)]
    (if (and (m/not-neg? steps-x) (m/<= steps-x nx-) (m/not-neg? steps-y) (m/<= steps-y ny-))
      (let [i (cell-start steps-x nx)
            j (cell-start steps-y ny)
            fx (m/- steps-x i)
            fy (m/- steps-y j)
            row (m/* j nx)
            row1 (m/* (m/long-inc j) nx)
            v00 (Array/aget values (m/long-add i row))
            v10 (Array/aget values (m/long-add (m/long-inc i) row))
            v01 (Array/aget values (m/long-add i row1))
            v11 (Array/aget values (m/long-add (m/long-inc i) row1))
            blend (m/+ (m/* (m/- 1.0 fx) (m/- 1.0 fy) v00) (m/* fx (m/- 1.0 fy) v10)
                       (m/* (m/- 1.0 fx) fy v01) (m/* fx fy v11))]
        ;; a NaN corner makes the blend NaN: return it unclamped (bounds over a NaN corner mean nothing)
        (if (m/nan? blend)
          blend
          (m/constrain blend (m/min (m/min v00 v10) (m/min v01 v11)) (m/max (m/max v00 v10) (m/max v01 v11)))))
      ##NaN)))

(defn source-dims
  "Gives the mapped dimensions a field source reads from its rows.

  Parameters:

  - `kind` (keyword): the source kind (see [[source-kind]]).

  Returns `[:x :y]` for `:points`, `[:x :y :value]` for `:gridded`, `[]` for `:function` (it reads no rows)."
  [kind]
  (case kind :points [:x :y] :gridded [:x :y :value] []))

(defn non-finite-counts
  "Counts the rows a field, contour or surface drops for a mapped value that isn't a finite number.

  Parameters:

  - `dims` (sequence): the mapped dimensions read, in order (see [[source-dims]]).
  - `mapping` (map): the merged mapping.
  - `groups` (map): the split rows, panel -> rows.

  Returns `{dim n}` with a key per dimension of `dims`: each row counted once, under the first dimension of `dims` without a finite value (`nil`, `NaN`, infinite and non-numeric alike); `{}` for no dimensions."
  [dims mapping groups]
  (let [accessors (mapv (fn [k] [k (data/row-accessor k (mapping k))]) dims)
        first-bad (fn [row] (some (fn [[k value-of]] (when-not (schema/finite? (value-of row)) k)) accessors))]
    (reduce (fn [counts row] (if-let [k (first-bad row)] (update counts k m/long-inc) counts))
            (zipmap dims (repeat 0))
            (mapcat val groups))))

(defn check-mapped!
  "Checks that a field chart's rows have a finite value of every mapped dimension it reads.

  Parameters:

  - `kind` (keyword): the source kind (see [[source-kind]]).
  - `mapping` (map): the merged mapping - `:x`, `:y` and, for a gridded source, `:value`.
  - `groups` (map): the split rows, panel -> rows.

  Returns `nil`; a function source reads no rows and passes, as do empty rows. Throws `ex-info {:key :mapping :in [:mapping dimension] :rows n}` for the first dimension without a finite value (see [[cljplot2.data.rows/check-mapped!]])."
  [kind mapping groups]
  (data/check-mapped! (mapcat val groups)
                      (map (fn [k] [k (data/row-accessor k (mapping k))]) (source-dims kind))
                      (fn [_ v] (schema/finite? v))))

(defn panels-without-field
  "Counts the panels with rows that got no field (e.g. one point under a bandwidth selector, see [[density]]).

  Parameters:

  - `groups` (map): the split rows, panel -> rows.
  - `field-panels` (set): the panels that got a field.

  Returns the count (a long), reported as `:dropped {:field n}`."
  ^long [groups field-panels]
  (count (filter (fn [[panel rows]] (and (seq rows) (not (contains? field-panels panel)))) groups)))

(defn axis-transforms
  "Gives the stat transforms of the plot's position axes.

  Parameters:

  - `plot-scales` (map): the plot's scale specs, `:x` and `:y` read.

  Returns `[tx ty]` (see [[cljplot2.scale.position/stat-transform]])."
  [plot-scales]
  [(scale/stat-transform (:x plot-scales)) (scale/stat-transform (:y plot-scales))])

(defn source-field
  "Gives the field of one panel's or group's rows (see the namespace doc).

  Parameters:

  - `kind` (keyword): the source kind of [[source-kind]].
  - `field-options` (map): the chart's field options (see [[source-options]]).
  - `mapping` (map): the merged mapping.
  - `rows` (sequence): the rows.
  - `plot-scales` (map): the plot's scale specs.

  Returns `{:f f :domain [[x0 x1] [y0 y1]]}`; `nil` for points or gridded data without rows (points: without finite ones, or one point without numeric bandwidths - see [[density]]).

  Throws the errors of [[function-domain]], [[lattice]] and [[density]]."
  [kind field-options mapping rows plot-scales]
  (case kind
    :function {:f (:f field-options) :domain (function-domain (:domain field-options) plot-scales)}
    :gridded (when (seq rows)
               (lattice rows (data/row-accessor :x (:x mapping)) (data/row-accessor :y (:y mapping))
                        (data/row-accessor :value (:value mapping)) (:interpolation field-options)))
    :points (let [x-of (data/row-accessor :x (:x mapping))
                  y-of (data/row-accessor :y (:y mapping))
                  pts (filterv (fn [[x y]] (and (schema/finite? x) (schema/finite? y))) (map (juxt x-of y-of) rows))]
              (when (seq pts)
                (density (map first pts) (map second pts) field-options (axis-transforms plot-scales))))))

;; complex domain colouring

(def wrap-methods
  "Wraps of a magnitude into `[0 1]` for [[domain-color]]."
  #{:log2 :log10 :log2+ :log10+ :sin :exp :sigmoid :frac})

(defn- wrap
  "Wraps a magnitude into `[0 1]` (old cljplot's complex plot).

  Parameters:

  - `method` (keyword): one of [[wrap-methods]] - `:log2` and `:log10` - the fractional part of |log v| (bands where v doubles or grows tenfold, the same for v and 1/v), `:log2+` and `:log10+` - the fractional part of log(v + 1) (bands where v + 1 doubles or grows tenfold), `:sin` - sin v scaled to `[0 1]`, `:exp` - 1 - e^-v, `:sigmoid`, `:frac` - the fractional part of v.
  - `v` (double): the magnitude, non-negative.

  Returns the wrapped value as a double; `NaN` for a `NaN` `v`, for an infinite `v` under every method but `:exp` and `:sigmoid` (1 there), and for `v` 0 under `:log2` and `:log10`."
  ^double [method ^double v]
  (case method
    :log2 (m/frac (m/log2 v))
    :log10 (m/frac (m/log10 v))
    :log2+ (m/frac (m/log2 (m/inc v)))
    :log10+ (m/frac (m/log10 (m/inc v)))
    :sin (m/norm (m/sin v) -1.0 1.0 0.0 1.0)
    :exp (m/- 1.0 (m/exp (m/- v)))
    :sigmoid (m/sigmoid v)
    :frac (m/frac v)))

(def hue-colorspaces
  "Colour spaces of [[domain-color]]: hue first (clojure2d `colorspaces*`, channels 0-255)."
  #{:HSI :HSB :HSV :HSL :HCL :HWB})

(defn- complex-color
  "Gives the colour of a complex number by domain colouring.

  Parameters:

  - `from-space` (function): a clojure2d `from-*` converter of a hue-first colour space.
  - `method` (keyword): the magnitude wrap, see [[wrap]].
  - `z` (`Vec2`): the complex number.
  - `gamma` (double): a positive exponent the wrapped magnitude is raised to; below 1 it raises the third channel, above 1 it lowers it, 1 keeps it.

  Returns the colour: hue - arg z measured from the positive real axis (0 - red, `pi/2`, `pi`, `3pi/2` round the hue circle), the third channel - the wrapped |z| raised to `gamma`, the second - 3/4 to full along it; a non-finite argument counts as 0, a non-finite wrapped magnitude (a pole, or a zero under `:log2` and `:log10`) as 1."
  [from-space method ^Vec2 z ^double gamma]
  (let [raw-angle (cx/arg z)
        ;; arg in [-pi, pi] to [0, 2pi): the positive real axis has hue 0 (red)
        angle (cond (not (m/valid-double? raw-angle)) 0.0
                    (m/neg? raw-angle) (m/+ raw-angle m/TWO_PI)
                    :else raw-angle)
        wrapped (wrap method (cx/abs z))
        bright (m/pow (if (m/valid-double? wrapped) wrapped 1.0) gamma)
        b (m/* 255.0 bright)]
    (from-space (c/color (m/norm angle 0.0 m/TWO_PI 0.0 255.0) (m/- 255.0 (m// (m/- 255.0 b) 4.0)) b))))

(def ^:private domain-color-options
  "Options of [[domain-color]]."
  [:map {:closed true}
   (schema/optional :wrap {:description "How the function wraps the magnitude of `f` into [0 1] for the brightness."
                           :default :log2
                           :cljplot2/value-meanings {:log2 "The fractional part of `abs(log2 v)`: bands where the magnitude doubles, the same for `v` and `1/v`; a zero is drawn like a pole."
                                                     :log10 "The fractional part of `abs(log10 v)`: bands where the magnitude grows tenfold, the same for `v` and `1/v`; a zero is drawn like a pole."
                                                     :log2+ "The fractional part of `log2(v + 1)`: bands where the magnitude plus 1 doubles; zeros are dark."
                                                     :log10+ "The fractional part of `log10(v + 1)`: bands where the magnitude plus 1 grows tenfold; zeros are dark."
                                                     :sin "`sin v` scaled to [0 1]."
                                                     :exp "`1 - e^-v`: dark at zeros, bright towards poles."
                                                     :sigmoid "The logistic function of `v`."
                                                     :frac "The fractional part of `v`: a band per unit of magnitude."}}
                    (into [:enum] (sort wrap-methods)))
   (schema/optional :gamma {:description "The exponent the function raises the wrapped magnitude to before it sets the third channel. Below 1 it brightens each band and above 1 it darkens it, while `1` keeps the wrapped magnitude; in `:HWB` the third channel is blackness, so the effect reverses."
                            :default 0.2
                            :cljplot2/example 1.0}
                    schema/finite-pos)
   (schema/optional :colorspace {:description "The hue-first colour space the function builds the colours in."
                                 :default :HSB
                                 :cljplot2/value-meanings {:HSI "Hue, saturation, intensity." :HSB "Hue, saturation, brightness."
                                                           :HSV "Hue, saturation, value." :HSL "Hue, saturation, lightness."
                                                           :HCL "Hue, chroma, luminance." :HWB "Hue, whiteness, blackness."}}
                    (into [:enum] (sort hue-colorspaces)))])

(defn domain-color
  "Gives the domain colouring of a complex function, as a `:pixel-color` function of [[cljplot2.chart.field]].

  Parameters:

  - `f` (function): a complex function `Vec2` -> `Vec2` of `fastmath.complex`, e.g. `cx/log`.
  - `options` (map): `:wrap` - how the magnitude is wrapped for the brightness (default `:log2`, see [[wrap]]); `:gamma` - a positive finite exponent the wrapped magnitude is raised to (default `0.2`; `1` keeps it); `:colorspace` - one of [[hue-colorspaces]] (default `:HSB`).

  Returns a function of a point `[x y]` giving the colour of `f(x + iy)`: hue - its argument (positive reals red, then counterclockwise through the hue circle), the third channel (brightness, or blackness in `:HWB`) - its wrapped magnitude raised to `:gamma`. Zeros and poles get a colour.

  Throws `ex-info` for bad options ([[domain-color-options]])."
  {:cljplot2/api true
   :cljplot2/arguments [{:name 'f :description "A complex function of `fastmath.complex` from `Vec2` to `Vec2`, e.g. `cx/log`."}]
   :cljplot2/returns "A `:pixel-color` function of a point `[x y]` that returns the colour of f(x + iy)."
   :cljplot2/options domain-color-options}
  ([f] (domain-color f {}))
  ([f {^double gamma :gamma wrap-method :wrap colorspace :colorspace :or {gamma 0.2 wrap-method :log2 colorspace :HSB} :as options}]
   (schema/check-options! domain-color-options options)
   (let [from-space (second (c/colorspaces* colorspace))]
     (fn [[x y]] (complex-color from-space wrap-method (f (cx/complex x y)) gamma)))))

(defn value-title
  "Gives the legend title of a field's computed value.

  Parameters:

  - `options` (map): the chart's options (they pick the source, see [[cljplot2.data.field/source-kind]]).
  - `mapping` (map): the merged mapping.

  Returns `Density` for points, the `:value` accessor's name for gridded data (`nil` for a function accessor), `nil` for a function field.

  See also [[cljplot2.chart.field/computed-aesthetics]]."
  [options mapping]
  (case (source-kind options mapping)
    :points "Density"
    :gridded (let [acc (:value mapping)] (when (keyword? acc) (name acc)))
    :function nil))
