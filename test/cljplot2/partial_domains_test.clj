(ns cljplot2.partial-domains-test
  "Tests of partial chart ranges (`[lo nil]` / `[nil hi]` filled from the data): the 3D charts' `:domain`, parallel `:limits`, image `:domain`, and the ranges without data that keep both ends."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [fastmath.core :as m]
            [cljplot2.core :as plot]
            [cljplot2.chart :as chart]
            [cljplot2.data.rows :as rows]
            [cljplot2.data.space3d :as space]
            [cljplot2.data.vector-field :as vf]
            [cljplot2.describe :as describe]
            [cljplot2.schema :as schema]
            [cljplot2.test-util :refer [error error-data same-pixels?]]))

(set! *warn-on-reflection* true)
(set! *unchecked-math* :warn-on-boxed)

(def ^:private options {:width 300 :height 260})

(defn- stats
  "The first chart's computed data of the only panel of a built `plot`."
  [plot]
  (-> (plot/build plot options) :stats first :data vals first))

(defn- error-in
  "The `:in` path of the error thrown building `plot`, `nil` without one."
  [plot]
  (:in (error-data #(plot/build plot options))))

(defn- message
  "The message of the error thrown building `plot`."
  [plot]
  (try (plot/build plot options) nil (catch Exception e (ex-message e))))

(def ^:private cloud-rows
  "z from 0 to 2.9 by 0.1, x the same, y cycling 0..4."
  (for [i (range 30)] {:x (m/* 0.1 (double i)) :y (mod i 5) :z (m/* 0.1 (double i))}))

(defn- cloud
  "A cloud plot of [[cloud-rows]] with chart `opts`."
  [opts]
  {:data cloud-rows :mapping {:x :x :y :y :z :z} :charts [(chart/cloud opts)]})

(defn- peak
  "z of a peak 20 high at the origin."
  [[^double x ^double y]]
  (m// 1.0 (m/+ 0.05 (m/+ (m/* x x) (m/* y y)))))

(deftest registered-types-test
  (testing "both range types are documented named types (the Types chapter)"
    (is (contains? schema/named-types :cljplot2.schema/partial-interval))
    (is (contains? describe/documented-types :cljplot2.data.space3d/axis-domain))))

(deftest completed-domain-test
  (testing "the error path is the caller's; the message names its key, a :domain adds the reverse hint"
    (is (= [0 5] (rows/completed-domain {:key :limits :in [:limits :hp]} [0 nil] [1 5])))
    (is (= {:key :limits :in [:limits :hp] :value [10 nil]}
           (error #(rows/completed-domain {:key :limits :in [:limits :hp]} [10 nil] [1 5]))))
    (is (= {:key :domain :in [:domain :z] :value [nil 1]}
           (error #(rows/completed-domain {:key :domain :in [:domain :z]} [nil 1] nil))))
    (let [msg (fn [k] (ex-message (try (rows/completed-domain {:key k :in [k]} [10 nil] [1 5]) (catch Exception e e))))]
      (is (str/includes? (msg :limits) "Partial :limits"))
      (is (not (str/includes? (msg :limits) ":reverse")))
      (is (str/includes? (msg :domain) "use its :reverse option")))))

(deftest in-domain-test
  (testing "a nil end is open; [nil nil] and nil bound nothing; full domains in either direction"
    (is (space/in-domain? [nil 5] 5.0))
    (is (space/in-domain? [nil 5] -1.0E9))
    (is (not (space/in-domain? [nil 5] 5.0001)))
    (is (space/in-domain? [5 nil] 5.0))
    (is (not (space/in-domain? [5 nil] 4.9999)))
    (is (space/in-domain? [nil nil] 1.0E9))
    (is (space/in-domain? nil 1.0E9))
    (is (space/in-domain? [5 0] 3.0))
    (is (not (space/in-domain? [5 0] 6.0)))))

(deftest axis-domain-test
  (testing "a full domain as given (also reversed); none or [nil nil] - the data's, nice"
    (is (= [0 10] (space/axis-domain :z [0 10] [3.0 4.0] 0.0)))
    (is (= [10 0] (space/axis-domain :z [10 0] [3.0 4.0] 0.0)))
    (is (= (space/data-domain [0.13 1.97] 0.0) (space/axis-domain :z nil [0.13 1.97] 0.0)))
    (is (= (space/data-domain [0.13 1.97] 0.0) (space/axis-domain :z [nil nil] [0.13 1.97] 0.0))))
  (testing "a partial domain: the given end exact, the completed domain made nice, ascending"
    (is (= [0.0 1.9] (space/axis-domain :z [nil 1.9] [0.13 1.85] 0.0)))
    (is (= [0.5 2.0] (space/axis-domain :z [0.5 nil] [0.6 1.97] 0.0)))
    (is (= [-0.5 1.9] (space/axis-domain :x [nil 1.9] [0.0 1.5] 0.5)) "the reach widens the open end before rounding")
    (is (= [0 120.0] (space/axis-domain :z [0 nil] [95.0 103.0] 0.0)) "the open end on a tick of the whole range")
    (let [[lo hi] (space/axis-domain :z [nil 2] [2.0] 0.0)]
      (is (m/< (double lo) 2.0) "a single value widened")
      (is (= 2 hi))))
  (testing "a partial domain without values is an error at the axis"
    (is (= {:key :domain :in [:domain :z] :value [nil 2]} (error #(space/axis-domain :z [nil 2] [] 0.0))))))

(deftest three-d-schema-test
  (testing "the 3D domain takes two different numbers or nil at an end"
    (doseq [d [[nil 5] [-1 nil] [nil nil] [5 -5]]]
      (is (nil? (error-in (cloud {:domain {:z d}}))) d))
    (doseq [d [[nil "a"] [1 1] [nil] [1 2 3] [##Inf nil]]]
      (is (= [:charts 0 :options :domain :z] (error-in (cloud {:domain {:z d}}))) (pr-str d))))
  (testing "[nil nil] is no domain"
    (is (same-pixels? (cloud {}) (cloud {:domain {:x [nil nil] :z [nil nil]}}) options))))

(deftest cloud-test
  (testing "points: [nil 2] keeps z up to 2, the top exact, the bottom the data's nice end"
    (let [{:keys [domains points]} (stats (cloud {:domain {:z [nil 2]}}))]
      (is (= [0.0 2] (:z domains)))
      (is (every? #(m/<= (double %) 2.0) (:z points)))
      (is (= 21 (count (:z points))))))
  (testing "[1 nil] keeps z from 1, the top the data's"
    (is (= [1 3.0] (:z (:domains (stats (cloud {:domain {:z [1 nil]}})))))))
  (testing "a given end at the data's minimum or maximum"
    (let [[lo hi] (:z (:domains (stats (cloud {:domain {:z [nil 0]}}))))]
      (is (m/< (double lo) 0.0))
      (is (= 0 hi)))
    (let [[lo hi] (:z (:domains (stats (cloud {:domain {:z [2.9 nil]}}))))]
      (is (= 2.9 lo))
      (is (m/> (double hi) 2.9))))
  (testing ":reverse runs a completed domain the other way; a reversed full pair stays reversed, :reverse turns it back"
    (is (= [2 0.0] (:z (:domains (stats (cloud {:domain {:z [nil 2]} :reverse #{:z}}))))))
    (is (= [3.0 1] (:z (:domains (stats (cloud {:domain {:z [1 nil]} :reverse #{:z}}))))))
    (is (= [3 0] (:z (:domains (stats (cloud {:domain {:z [3 0]}}))))))
    (is (= [0 3] (:z (:domains (stats (cloud {:domain {:z [3 0]} :reverse #{:z}})))))))
  (testing "spikes: the base stays inside the given end"
    (let [s (stats (cloud {:type :spikes :base 5 :domain {:z [nil 1]}}))]
      (is (m/== 1.0 (double (:base s))))
      (is (= 1 (second (:z (:domains s))))))
    (is (m/== 1.0 (double (:base (stats (cloud {:type :spikes :base 0 :domain {:z [1 nil]}})))))))
  (testing "bars: the reach widens the open x end; :bins: a partial domain bins over the completed range"
    (let [{:keys [domains]} (stats (cloud {:type :bars :domain {:x [nil 2]}}))]
      (is (m/== 2.0 (double (second (:x domains)))))
      (is (m/< (double (first (:x domains))) 0.0)))
    (let [{:keys [domains points]} (stats (cloud {:type :bars :bins [4 4] :domain {:x [1 nil]}}))]
      (is (= [1 3.0] (:x domains)))
      (is (m/== 20.0 (double (reduce m/+ 0.0 (:z points)))) "rows with x below 1 are left out of the counts"))
    (is (= 2 (second (:y (:domains (stats (cloud {:type :bars :bins [4 4] :domain {:y [nil 2]}}))))))))
  (testing "no data on the given side is an error at the axis"
    (is (= [:domain :z] (error-in (cloud {:domain {:z [5 nil]}}))))
    (is (= [:domain :z] (error-in (cloud {:domain {:z [nil -1]}})))))
  (testing "a categorical axis takes no explicit domain, a partial one either; [nil nil] is none"
    (let [cat-plot (fn [d] {:data (map #(assoc % :k (str "k" (:y %))) cloud-rows) :mapping {:x :k :y :x :z :z} :charts [(chart/cloud {:domain {:x d}})]})]
      (is (= [:domain :x] (error-in (cat-plot [nil 2]))))
      (is (nil? (error-in (cat-plot [nil nil])))))))

(def ^:private lattice
  "A 5 x 5 lattice of z = x y (0 to 16)."
  (for [x (range 5) y (range 5)] {:x x :y y :z (m/* (double x) (double y))}))

(deftest surface-test
  (testing "a function surface: :z [nil 5] drops the quads above 5, the bottom from the surface"
    (let [{:keys [domains mesh]} (stats {:charts [(chart/surface {:f peak :domain {:x [-2 2] :y [-2 2] :z [nil 5]} :n 40})]})]
      (is (= 5 (second (:z domains))))
      (is (m/< (double (first (:z domains))) 1.0))
      (is (every? #(m/<= (double (% 2)) 5.0) (remove nil? (:nodes mesh))))))
  (testing "a function surface needs both ends of :x and :y, rejected at build"
    (doseq [d [{:x [nil 2] :y [-2 2]} {:x [-2 2] :y [-2 nil]} {:x [nil nil] :y [-2 2]} {:y [-2 2]}]]
      (is (= [:charts 0 :options :domain] (error-in {:charts [(chart/surface {:f peak :domain d})]})) d)))
  (testing "a density surface completes a partial :x from its density domain, either end"
    (let [density (fn [d] (:x (:domains (stats {:data cloud-rows :mapping {:x :x :y :z} :charts [(chart/surface {:density true :domain {:x d}})]}))))]
      (let [[lo hi] (density [nil 1.5])]
        (is (m/< (double lo) 0.0) "the open end from the density domain")
        (is (m/== 1.5 (double hi))))
      (let [[lo hi] (density [0.5 nil])]
        (is (m/== 0.5 (double lo)))
        (is (m/> (double hi) 2.9)))))
  (testing "a density surface without any density skips the completion (no mesh), as with a full domain"
    (is (nil? (error-in {:data [{:x 1 :y 2}] :mapping {:x :x :y :y} :charts [(chart/surface {:density true :domain {:x [nil 1.5]}})]}))))
  (testing "a gridded surface: a partial z clips and completes"
    (is (= [0.0 9] (:z (:domains (stats {:data lattice :mapping {:x :x :y :y :z :z} :charts [(chart/surface {:domain {:z [nil 9]}})]}))))))
  (testing "no data on the given side is an error at the axis: gridded, function, density"
    (is (= [:domain :z] (error-in {:data lattice :mapping {:x :x :y :y :z :z} :charts [(chart/surface {:domain {:z [20 nil]}})]})))
    (is (= [:domain :z] (error-in {:charts [(chart/surface {:f peak :domain {:x [-2 2] :y [-2 2] :z [30 nil]}})]})))
    (is (= [:domain :x] (error-in {:data cloud-rows :mapping {:x :x :y :z} :charts [(chart/surface {:density true :domain {:x [50 nil]}})]})))))

(deftest several-charts-test
  (testing "several 3D charts need both ends of every axis; a partial or [nil nil] domain doesn't count"
    (let [two (fn [z] {:data cloud-rows :mapping {:x :x :y :y :z :z}
                       :charts [(chart/cloud {:domain {:x [0 3] :y [0 4] :z z}}) (chart/cloud {:domain {:x [0 3] :y [0 4] :z z}})]})]
      (is (= [:charts] (error-in (two [nil 5]))))
      (is (= [:charts] (error-in (two [nil nil]))))
      (is (str/includes? (message (two [nil 5])) "both ends"))
      (is (nil? (error-in (two [0 5])))))))

(def ^:private cars
  "Rows of three numeric variables and a text one."
  (for [i (range 12)] {:hp (m/+ 50.0 (m/* 10.0 (double i))) :mpg (m/- 30.0 (double i)) :wt (m/* 0.3 (double i)) :s "a"}))

(defn- parallel-plot
  "A parallel plot of [[cars]] with chart `opts`."
  [opts]
  {:data cars :charts [(chart/parallel (merge {:variables [:hp :mpg :wt]} opts))]})

(defn- axis
  "The axis of variable `k` of a parallel plot with chart `opts`."
  [opts k]
  (first (filter #(= k (:key %)) (:axes (stats (parallel-plot opts))))))

(deftest parallel-test
  (testing "[0 nil] - 0 to the variable's data maximum; [nil 40] - its minimum to 40"
    (is (= [0.0 160.0] (:domain (axis {:limits {:hp [0 nil]}} :hp))))
    (is (= [19.0 40.0] (:domain (axis {:limits {:mpg [nil 40]}} :mpg))))
    (is (= [0.0 (m/* 0.3 11.0)] (:domain (axis {:limits {:hp [0 nil]}} :wt))) "no limits - the data range"))
  (testing "every scaling draws with partial limits; :uniminmax and :globalminmax read the completed domain"
    (doseq [s [:std :robust :uniminmax :globalminmax :center]]
      (is (nil? (error-in (parallel-plot {:scaling s :limits {:hp [0 nil]}}))) s))
    (is (= {:offset 0.0 :scale 160.0} (select-keys (axis {:scaling :uniminmax :limits {:hp [0 nil]}} :hp) [:offset :scale])))
    (is (= [0.0 160.0] (:domain (axis {:scaling :globalminmax :limits {:hp [0 nil]}} :hp)))))
  (testing "a single data value at the given end widens; no rows: the given end widened"
    (let [flat (for [_ (range 3)] {:a 5.0 :b 1.0})]
      (is (= [5.0 5.5] (:domain (first (:axes (stats {:data flat :charts [(chart/parallel {:variables [:a :b] :limits {:a [5 nil]}})]})))))))
    (let [axes (:axes (stats {:data [] :charts [(chart/parallel {:variables [:a :b] :limits {:a [5 nil] :b [nil 2]}})]}))]
      (is (= [[5.0 5.5] [1.5 2.0]] (mapv :domain axes)) "no rows")))
  (testing "[nil nil] is no limits; no data on the open side is an error at the limit"
    (is (same-pixels? (parallel-plot {}) (parallel-plot {:limits {:hp [nil nil]}}) options))
    (is (= [:limits :hp] (error-in (parallel-plot {:limits {:hp [500 nil]}}))))
    (is (= [:limits :hp] (error-in (parallel-plot {:limits {:hp [nil 50]}})))))
  (testing "a variable without numbers: partial limits are an error at the limit, [nil nil] at :variables, full limits draw"
    (is (= [:limits :s] (error-in (parallel-plot {:variables [:hp :s] :limits {:s [0 nil]}}))))
    (is (= :variables (:key (error-data #(plot/build (parallel-plot {:variables [:hp :s] :limits {:s [nil nil]}}) options)))))
    (is (nil? (error-in (parallel-plot {:variables [:hp :s] :limits {:s [0 1]}})))))
  (testing "the partial interval schema"
    (doseq [d [[5 1] [1 1] [nil "a"] [##Inf nil] [nil] [1 2 3]]]
      (is (= [:charts 0 :options :limits :hp] (error-in (parallel-plot {:limits {:hp d}}))) (pr-str d)))))

(deftest image-test
  (let [scatter (fn [dom] {:data (for [i (range 10)] {:x (m/+ 2.0 (m/* 0.3 (double i))) :y (m/* 0.1 (double i))})
                           :mapping {:x :x :y :y}
                           :charts [(chart/scatter) (chart/image (cond-> {:f (fn [_] nil)} dom (assoc :domain dom)))]})
        x-domain (fn [dom] (get-in (plot/build (scatter dom) options) [:finalized-scales :x :domain]))]
    (testing "a partial range reaches its given end only; the open end follows the scatter"
      (let [[lo hi] (x-domain {:x [0 nil] :y [0 1]})]
        (is (m/<= (double lo) 0.0))
        (is (m/< (double hi) 5.0)))
      (is (m/>= (double (second (x-domain {:x [nil 10] :y [0 1]}))) 10.0))
      (is (= (x-domain {:x [nil nil] :y [0 1]}) (x-domain nil)) "a [nil nil] axis is untouched beside a given one")
      (is (= (x-domain {:x [nil nil] :y [nil nil]}) (x-domain nil))))
    (testing "an image alone with a partial range: the given end widened around itself (it needs both ends alone)"
      (is (= [-1.0 1.0] (get-in (plot/build {:charts [(chart/image {:f (fn [_] nil) :domain {:x [0 nil] :y [0 1]}})]} options)
                                [:finalized-scales :x :domain]))))))

(deftest ranges-without-data-test
  (testing "ranges with no data to fill an end keep both ends"
    (doseq [[label plot in] [["field :f" {:charts [(chart/field {:f peak :domain {:x [nil 1] :y [0 1]}})]} [:charts 0 :options :domain :x 0]]
                             ["contour :f" {:charts [(chart/contour {:f peak :domain {:x [0 1] :y [0 nil]}})]} [:charts 0 :options :domain :y 1]]
                             ["pp" {:charts [(chart/pp {:x-distribution [:normal] :y-distribution [:normal] :domain [nil 1]})]} [:charts 0 :options :domain]]
                             ["surface :u" {:charts [(chart/surface {:fu (fn [[u v]] [u v 0]) :u [nil 1] :v [0 1]})]} [:charts 0 :options :u 0]]
                             ["surface :v" {:charts [(chart/surface {:fu (fn [[u v]] [u v 0]) :u [0 1] :v [0 nil]})]} [:charts 0 :options :v 1]]
                             ["function :domain" {:charts [(chart/function {:f (fn [x] x) :domain [0 nil]})]} [:charts 0 :options :domain]]]]
      (is (= in (error-in plot)) label))
    (is (= {:key :x :in [:domain :x] :value [nil 1]} (error #(vf/arrows (fn [[x y]] [y x]) {:domain {:x [nil 1] :y [0 1]}}))) "arrows")))
