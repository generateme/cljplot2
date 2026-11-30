(ns cljplot2.function-callables-test
  "Tests of the functions `chart/function` accepts in `:f` / `:parametric`: any callable except collections, keywords
  and symbols (e.g. a fastmath polynomial object, a record implementing `IFn`), alone, in a vector, in `[label f]`
  pairs or in a map."
  (:require [clojure.test :refer [deftest is testing]]
            [fastmath.core :as m]
            [fastmath.polynomials :as poly]
            [fastmath.interpolation]
            [cljplot2.core :as plot]
            [cljplot2.chart :as chart]
            [cljplot2.test-util :refer [error same-pixels?]])
  (:import [java.awt.image BufferedImage]))

(set! *warn-on-reflection* true)
(set! *unchecked-math* :warn-on-boxed)

(def ^:private p (poly/polynomial [1.0 -2.0 0.0 1.0]))

(def ^:private options {:width 300 :height 200})

(defn- plot-of
  [f]
  {:charts [(chart/function {:f f :domain [-2 2] :mapping {:color :function}})]})

(defn- image
  [f]
  (plot/render-image (plot-of f) options))

(deftest callables-test
  (testing "a polynomial object draws like the same function"
    (is (instance? BufferedImage (image p)))
    (is (same-pixels? (plot-of (fn [x] (p x))) (plot-of p) options)))
  (testing "in a vector, in labelled pairs and in a map"
    (is (instance? BufferedImage (image [p (poly/derivative p)])))
    (is (same-pixels? (plot-of [["p" (fn [x] (p x))]]) (plot-of [["p" p]]) options))
    (is (instance? BufferedImage (image {"p" p "q" (poly/derivative p)}))))
  (testing "a record implementing IFn is a function"
    (let [f (fastmath.interpolation/loess (range 10) (map (fn [^long i] (m/* i i)) (range 10)))]
      (is (record? f))
      (is (same-pixels? (plot-of (fn [x] (f x))) (plot-of f) options))))
  (testing "collections, keywords and symbols are not functions"
    (is (= :f (:key (error #(image :x)))))
    (is (= :f (:key (error #(image 'x)))))
    (is (= :f (:key (error #(image #{1 2})))))
    (is (= :f (:key (error #(image [["p" [1 2]]]))))))
  (testing "a parametric curve of callables"
    (is (instance? BufferedImage
                   (plot/render-image {:charts [(chart/function {:parametric (fn [t] [(p t) t]) :t [0 1]})]}
                                      {:width 200 :height 200})))))
