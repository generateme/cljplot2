(ns cljplot2.formula-levels-test
  "Tests of formula and runs values (`plot/math`, `plot/runs`) as categorical levels: validity, kinds, strip levels, ordering by source text, and level texts in legends, axes, facet strips, hierarchies and 3D frames."
  (:require [clojure.test :refer [deftest is testing]]
            [fastmath.core :as m]
            [cljplot2.core :as plot]
            [cljplot2.chart :as chart]
            [cljplot2.content.label :as label]
            [cljplot2.content.legend :as legend]
            [cljplot2.data.facet :as facet]
            [cljplot2.data.group :as group]
            [cljplot2.data.hierarchy :as hierarchy]
            [cljplot2.data.rows :as rows]
            [cljplot2.data.text :as text]
            [cljplot2.scale.aesthetic :as aesthetic]
            [cljplot2.test-util :refer [error error-data same-pixels?]])
  (:import [java.awt.image BufferedImage]))

(set! *warn-on-reflection* true)
(set! *unchecked-math* :warn-on-boxed)

(def ^:private options {:width 400 :height 260})

(defn- tex
  "A formula value of `source`."
  [source]
  (plot/math source))

(defn- renders?
  "Tests whether a plot renders to an image."
  [p]
  (instance? BufferedImage (plot/render-image p options)))

(defn- built
  "The plot `p` built with the test's render options."
  [p]
  (plot/build p options))

(defn- t2
  "The Chebyshev polynomial T2."
  ^double [^double x]
  (m/- (m/* 2.0 x x) 1.0))

(defn- t3
  "The Chebyshev polynomial T3."
  ^double [^double x]
  (m/- (m/* 4.0 x x x) (m/* 3.0 x)))

(defn- functions
  "A function plot of `fs` coloured by label."
  [fs]
  {:charts [(chart/function {:f fs :domain [-1 1] :mapping {:color :function}})]})

(defn- dropped
  "The first chart's dropped counts of a built plot."
  [p]
  (get-in (built p) [:stats 0 :dropped]))

(defn- color-legend-labels
  "The colour legend's entry labels of a built plot."
  [p]
  (mapv :label (aesthetic/legend-entries :color (get-in (built p) [:finalized-scales :color]))))

(def ^:private level-rows
  "Rows whose `:g` holds formula values, a string and a runs value."
  [{:x 1 :y 1 :g (tex "\\beta")} {:x 2 :y 2 :g (tex "\\alpha")} {:x 3 :y 3 :g "c"} {:x 4 :y 2 :g (plot/runs "r " (tex "x^2"))}])

(def ^:private dollar-rows
  "[[level-rows]] with every formula value written as its dollar string."
  (mapv #(update % :g text/source-text) level-rows))

(def ^:private sorted-g
  "The levels of [[level-rows]] sorted by source."
  [(tex "\\alpha") (tex "\\beta") "c" (plot/runs "r " (tex "x^2"))])

(deftest validity-test
  (testing "formula and runs values are valid values; other maps aren't"
    (is (rows/valid-value? (tex "a")))
    (is (rows/valid-value? (plot/runs "a " (tex "b"))))
    (is (rows/valid-value? (plot/runs)) "an empty runs value")
    (is (not (rows/valid-value? {:a 1}))))
  (testing "the reported cases render and drop no row"
    (doseq [fs [[[(tex "T_2") t2] [(tex "T_3") t3]] [[(tex "T_2") t2] ["$T_3$" t3]] [["$T_2$" t2] ["$T_3$" t3]] {(tex "T_2") t2 (tex "T_3") t3}]]
      (is (renders? (functions fs)))
      (is (= {:color 0} (dropped (functions fs))))))
  (testing "legend labels of the mixed case, a map :f and a single formula label"
    (is (= [(tex "T_2") "$T_3$"] (color-legend-labels (functions [[(tex "T_2") t2] ["$T_3$" t3]]))))
    (is (= #{(tex "T_2") (tex "T_3")} (set (color-legend-labels (functions {(tex "T_2") t2 (tex "T_3") t3})))))
    (is (= [(tex "T_2")] (color-legend-labels (functions [[(tex "T_2") t2]])))))
  (testing "empty formula texts render as levels"
    (is (renders? {:data [{:x 1 :y 1 :g (plot/runs)} {:x 2 :y 2 :g (tex "")}] :mapping {:x :x :y :y :color :g} :charts [(chart/scatter)]})))
  (testing "a formula value mixed with numbers is a mixed-kinds mapping error naming formula values"
    (let [p {:data [{:x 1 :y 1 :g 1} {:x 2 :y 2 :g (tex "a")}] :mapping {:x :x :y :g} :charts [(chart/scatter)]}
          d (error-data #(built p))]
      (is (= [:mapping :y] (:in d)))
      (is (= #{:numeric :categorical} (:kinds d)))
      (is (re-find #"formula values" (try (built p) nil (catch Exception e (ex-message e)))))))
  (testing "formula values on a continuous-only colour scale are rejected"
    (is (= [:scales :color :kind] (:in (error #(built {:data level-rows :mapping {:x :x :y :y :color :g} :charts [(chart/scatter)]
                                                       :scales {:color {:kind :linear}}})))))))

(deftest ordering-test
  (testing "formula values sort by their source among strings, never by their printed map"
    (is (= sorted-g (rows/sorted-levels :color (map :g level-rows) :domain)))
    (is (= [(tex "a") "$b$" (tex "c")] (rows/sorted-levels :color [(tex "c") "$b$" (tex "a")] :domain)))
    (is (= [(plot/runs "#1 " (tex "x")) (tex "a")] (rows/sorted-levels :color [(tex "a") (plot/runs "#1 " (tex "x"))] :domain)))
    (is (= [(tex "a") (tex "b")] (rows/sorted-levels :color [(tex "b") (tex "a") (tex "b")] :domain)) "duplicates give one level")
    (is (= "$T_2$" (rows/level-sort-key (tex "T_2"))))
    (is (= :a (rows/level-sort-key :a))))
  (testing "levels of one source stay distinct, in first-appearance order"
    (is (= ["$a$" (tex "a")] (rows/sorted-levels :color ["$a$" (tex "a")] :domain)))
    (is (= [(tex "a") "$a$"] (rows/sorted-levels :color [(tex "a") "$a$"] :domain)))
    (is (= ["$a$" (plot/runs (tex "a")) (tex "a")] (rows/sorted-levels :color ["$a$" (plot/runs (tex "a")) (tex "a")] :domain))))
  (testing "an aesthetic scale keeps the tie order beyond 8 levels (no hash-map order)"
    (doseq [first-a ["$a$" (tex "a")]
            :let [other (if (string? first-a) (tex "a") "$a$")
                  rs (map-indexed (fn [i g] {:x i :y i :g g}) (concat [first-a other] (map #(str "z" %) (range 10))))
                  domain (get-in (built {:data rs :mapping {:x :x :y :y :color :g} :charts [(chart/scatter)]}) [:scale-specs :color :domain])]]
      (is (= [first-a other] (take 2 domain)))))
  (testing "values that don't compare still ask for a :domain"
    (is (= [:mapping :color] (:in (error-data #(rows/sorted-levels :color [:a (tex "b")] :domain)))))
    (is (= [:mapping :color] (:in (error-data #(rows/sorted-levels :color [:a "b"] :domain)))))
    (is (= {:key :domain :in [:mapping :color]}
           (select-keys (error #(built {:data [{:x 1 :y 1 :g :a} {:x 2 :y 2 :g (tex "b")}] :mapping {:x :x :y :y :color :g} :charts [(chart/scatter)]}))
                        [:key :in])))
    (is (= [:a :b] (rows/sorted-levels :color [:b :a] :domain)) "without formula values unchanged"))
  (testing "an aesthetic scale over data formula values"
    (is (= sorted-g (get-in (built {:data level-rows :mapping {:x :x :y :y :color :g} :charts [(chart/scatter)]}) [:scale-specs :color :domain]))))
  (testing "groups follow the legend order: group keys, dodged bars"
    (is (= [[(tex "a")] [(tex "b")]] (group/ordered-keys [[(tex "b")] [(tex "a")]] [:color] {})))
    (let [dodge (fn [rs] {:data rs :mapping {:x :x :y :y :color :g} :charts [(chart/bar {:position :dodge})]})
          rs (for [x ["p" "q"] [i g] [[1 (tex "\\beta")] [2 (tex "\\alpha")]]] {:x x :y i :g g})]
      (is (same-pixels? (dodge rs) (dodge (map #(update % :g text/source-text) rs)) options))))
  (testing ":order-by orders formula levels of a band axis and of facets"
    (is (= [(tex "\\beta") (tex "\\alpha") (plot/runs "r " (tex "x^2")) "c"]
           (get-in (built {:data level-rows :mapping {:x :g :y :y} :charts [(chart/bar)] :scales {:x {:order-by (fn [rs] (:y (first rs)))}}})
                   [:finalized-scales :x :tick-labels])))
    (is (= [(plot/runs "r " (tex "x^2")) "c" (tex "\\alpha") (tex "\\beta")]
           (get-in (built {:data level-rows :mapping {:x :x :y :y :facet :g} :charts [(chart/scatter)] :scales {:facet {:order-by (fn [rs] (m/- (double (:x (first rs)))))}}})
                   [:split :facets :levels :facet]))))
  (testing "the function chart keeps its label order"
    (is (= [(tex "T_3") (tex "T_2")] (color-legend-labels (functions [[(tex "T_3") t3] [(tex "T_2") t2]]))))))

(deftest level-texts-test
  (testing "formula data draws as the same data written as dollar strings: facet strips, a 3D axis, band ticks, a legend"
    (doseq [[mapping ch] [[{:x :x :y :y :facet :g} (chart/scatter)] [{:x :g :y :x :z :y} (chart/cloud)]
                          [{:x :g :y :y} (chart/bar)] [{:x :x :y :y :color :g} (chart/scatter)]]]
      (is (same-pixels? {:data level-rows :mapping mapping :charts [ch]} {:data dollar-rows :mapping mapping :charts [ch]} options)
          (str mapping))))
  (testing "legend labels are the formula values, for scatter and line colours"
    (is (= sorted-g (color-legend-labels {:data level-rows :mapping {:x :x :y :y :color :g} :charts [(chart/scatter)]})))
    (is (= sorted-g (color-legend-labels {:data level-rows :mapping {:x :x :y :y :color :g} :charts [(chart/line)]}))))
  (testing "NA after formula levels"
    (is (= (conj sorted-g "NA") (color-legend-labels {:data (conj level-rows {:x 5 :y 1 :g nil}) :mapping {:x :x :y :y :color :g} :charts [(chart/scatter)]})))
    (is (= [(tex "a") "NA"] (color-legend-labels {:data [{:x 1 :y 1 :g (tex "a")} {:x 2 :y 2 :g nil}] :mapping {:x :x :y :y :color :g} :charts [(chart/scatter)]}))))
  (testing "an explicit colour domain of formula values: its order, values outside it dropped or drawn as NA"
    (let [p {:data level-rows :mapping {:x :x :y :y :color :g} :charts [(chart/scatter)]
             :scales {:color {:domain [(tex "\\beta") (tex "\\alpha")]}}}]
      (is (= [(tex "\\beta") (tex "\\alpha")] (color-legend-labels p)))
      (is (= 2 (:color (dropped p))))
      (is (= [(tex "\\beta") (tex "\\alpha")] (take 2 (color-legend-labels (assoc-in p [:scales :color :out-of-domain] :as-na)))))
      (is (= 3 (count (color-legend-labels (assoc-in p [:scales :color :out-of-domain] :as-na)))))))
  (testing "a user :formatter receives the value; its text, or its formula, is the label"
    (let [seen (atom [])
          labels (color-legend-labels {:data level-rows :mapping {:x :x :y :y :color :g} :charts [(chart/scatter)]
                                       :scales {:color {:formatter (fn [v] (swap! seen conj v) "x")}}})]
      (is (some #{(tex "\\alpha")} @seen))
      (is (every? #{"x"} labels)))
    (is (every? #{(tex "z")} (color-legend-labels {:data level-rows :mapping {:x :x :y :y :color :g} :charts [(chart/scatter)]
                                                    :scales {:color {:formatter (fn [_] (tex "z"))}}}))))
  (testing "the provisional legend (the panel size estimate) measures the formula value, not its printed map"
    (let [b (built {:data [{:x 1 :y 1 :g (tex "a")}] :mapping {:x :x :y :y :color :g} :charts [(chart/scatter)]})]
      (is (= [(tex "a")] (mapv :label (:entries (first (legend/provisional-legends b (:charts (:split b))))))))))
  (testing "keyword and number levels keep their text"
    (is (= [":a" "1"] (mapv :label (aesthetic/legend-entries :shape {:kind :ordinal :domain [:a 1]})))))
  (testing "facet strip text, name-text, value-text and hierarchy labels keep formula values"
    (is (= (tex "a") (facet/label {} (tex "a"))))
    (is (= "b" (facet/label {} "b")))
    (is (= "NA" (facet/label {} nil)))
    (is (= (tex "a") (label/name-text (tex "a"))))
    (is (= (tex "a") (label/value-text (tex "a"))))
    (is (= "a" (label/name-text :a)))
    (is (= (tex "a") (hierarchy/label-text true {:name (tex "a")} {})))
    (is (= (tex "s") (hierarchy/label-text (fn [_] (tex "s")) {:name "n"} {})))
    (is (= "n" (hierarchy/label-text true {:name "n"} {}))))
  (testing "a treemap of formula names draws as dollar-string names"
    (let [tm (fn [rs] {:data rs :mapping {:hierarchy [:g] :value :y} :charts [(chart/treemap)]})]
      (is (same-pixels? (tm level-rows) (tm dollar-rows) options)))))

(deftest band-axis-test
  (testing "bar over formula levels: strip levels, band tick labels kept as values"
    (is (= [(tex "\\beta") (tex "\\alpha") "c" (plot/runs "r " (tex "x^2"))]
           (get-in (built {:data level-rows :mapping {:x :g :y :y} :charts [(chart/bar)]}) [:finalized-scales :x :tick-labels]))))
  (testing "a user :formatter's text wins over a formula tick"
    (is (= ["x" "x" "x" "x"]
           (get-in (built {:data level-rows :mapping {:x :g :y :y} :charts [(chart/bar)] :scales {:x {:formatter (fn [_] "x")}}})
                   [:finalized-scales :x :tick-labels]))))
  (testing "an explicit domain of formula values makes bands"
    (is (= :bands (get-in (built {:data level-rows :mapping {:x :g :y :y} :charts [(chart/scatter)]
                                  :scales {:x {:domain sorted-g}}})
                          [:finalized-scales :x :kind])))))

(deftest data-texts-test
  (testing "text chart labels from formula data values render and differ from dollar-free strings (a regression guard: they already worked)"
    (let [p (fn [l] {:data [{:x 1 :y 1 :l l} {:x 2 :y 2 :l l}] :charts [(chart/text {:mapping {:x :x :y :y :label :l}})]})]
      (is (renders? (p (tex "\\sqrt{x}"))))
      (is (not (same-pixels? (p (tex "\\sqrt{x}")) (p "\\sqrt{x}") options)))))
  (testing "an invalid formula in data fails at build (the legend is measured), keyed :text without a path"
    (let [e (error #(built {:data [{:x 1 :y 1 :g (tex "\\undefinedcommand")}] :mapping {:x :x :y :y :color :g} :charts [(chart/scatter)]}))]
      (is (= :text (:key e)))
      (is (nil? (:in e))))))
