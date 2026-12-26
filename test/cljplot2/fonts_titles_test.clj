(ns cljplot2.fonts-titles-test
  "Default font Lato (bundled faces, fallback of text shapes), formulas scaled to the font beside them, plot titles over
  the main panels (their edges, flush text, shrunk before they are wrapped) and the shared styles of the default theme."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest testing is are]]
            [cljplot2.chart :as chart]
            [cljplot2.content.label :as label]
            [cljplot2.core :as plot]
            [cljplot2.data.text :as text]
            [cljplot2.graphics.font :as font]
            [cljplot2.graphics.measure :as measure]
            [cljplot2.graphics.shape :as shape]
            [cljplot2.layout.grid :as grid]
            [cljplot2.theme :as theme])
  (:import [fastmath.vector Vec2]
           [java.awt Font Shape]
           [java.awt.image BufferedImage]))

(def ^:private rows
  (vec (for [i (range 30)] {:x (* 1000 i) :y (* 1000000 (mod (* i 7) 13)) :g (["a" "b" "c"] (mod i 3)) :h (["p" "q"] (mod i 2))})))

(def ^:private scatter-plot
  {:data rows :mapping {:x :x :y :y} :charts [(chart/scatter)]})

(def ^:private size {:width 500 :height 400})

;; default theme

(deftest shared-styles-test
  (testing "the axes differ only in their tick spacing"
    (let [{:keys [x y]} (:axis theme/default-theme)]
      (is (= [80 50] (map :tick-spacing [x y])))
      (is (= (dissoc x :tick-spacing) (dissoc y :tick-spacing)))))
  (testing "a role gives only what differs from the base; the base gives no key a role may lack"
    (is (= {:font "Lato" :font-style :plain :color :black :inset 2 :align [:center :middle] :size 9}
           (get-in theme/default-theme [:text :tree-label]))))
  (testing "only fitted roles have a least size; the title's is 10"
    (is (= {:title 10 :strip 7 :axis-title 8 :annotation 6 :sankey-label 6 :radial-label 5}
           (into {} (keep (fn [[role style]] (when-let [least (:min-size style)] [role least]))) (:text theme/default-theme))))))

;; fonts

(deftest default-font-files-test
  (testing "text shapes and the theme share one default"
    (is (= font/default-font shape/*text-font* (get-in theme/default-theme [:text :annotation :font])))
    (is (contains? font/bundled-fonts font/default-font))
    (is (contains? font/bundled-fonts font/fallback-font)))
  (testing "upright digits have equal widths (Lato's italic 6 is narrower)"
    (doseq [style [:plain :bold]
            :let [f (font/resolve-font font/default-font style 1000)
                  context (java.awt.font.FontRenderContext. nil java.awt.RenderingHints/VALUE_TEXT_ANTIALIAS_ON java.awt.RenderingHints/VALUE_FRACTIONALMETRICS_ON)]]
      (is (= 1 (count (distinct (map #(Math/round (.getWidth (.getStringBounds ^Font f (str %) context))) (range 10))))) (str style))))
  (testing "a theme naming the former default still draws"
    (is (some? (plot/render-image (assoc scatter-plot :theme {:text {:title {:font "DejaVu Sans Mono"}}} :labels {:title "t"}) size)))))

(defn- outline-size
  "`[w h]` of the outline of `text` as a text shape in `font`, rounded."
  [text font]
  (let [bounds (.getBounds2D ^Shape (#'shape/text-outline text font))]
    [(Math/round (.getWidth bounds)) (Math/round (.getHeight bounds))]))

(deftest text-shape-fallback-test
  (testing "a text the font shows is drawn in it"
    (is (not= (outline-size "A" "Lato") (outline-size "A" "DejaVu Sans Mono"))))
  (testing "a character it lacks comes from DejaVu Sans Mono"
    (is (= (outline-size "★" "Lato") (outline-size "★" "DejaVu Sans Mono"))))
  (testing "the whole text changes font, so its letters match"
    (is (= (outline-size "A★" "Lato") (outline-size "A★" "DejaVu Sans Mono"))))
  (testing "an emoji comes from the emoji font, the letters beside it keep theirs"
    (is (= (outline-size "🐄" "Lato") (outline-size "🐄" "Noto Emoji")))
    (is (< (first (outline-size "A🐄" "Lato")) (first (outline-size "WWWA🐄" "Lato"))))
    (is (not= (outline-size "A🐄" "Lato") (outline-size "A🐄" "DejaVu Sans Mono"))))
  (testing "characters of both fallbacks in one text"
    (is (= (outline-size "★🐄" "Lato") (outline-size "★🐄" "DejaVu Sans Mono"))))
  (testing "an empty text has no outline"
    (is (= [0 0] (outline-size "" "Lato")))))

;; formulas

(deftest glyph-height-test
  (let [lato (font/resolve-font "Lato" :plain 12)]
    (is (< 0.50 (font/glyph-height lato \x) 0.52))
    (is (< 0.71 (font/glyph-height lato \H) 0.73))
    (is (= (font/glyph-height lato \x) (font/glyph-height (font/resolve-font "Lato" :plain 40) \x)) "a fraction of the size")
    (is (zero? (font/glyph-height lato \★)) "no glyph")
    (is (zero? (font/glyph-height lato \space)) "an empty glyph")))

(deftest formula-scale-test
  (let [scale (fn [font size] (#'label/formula-scale (font/resolve-font font :plain size)))]
    (are [font expected] (< (- expected 0.01) (scale font 12) (+ expected 0.01))
      "Lato" 1.11
      "DejaVu Sans Mono" 1.16)
    (is (= (scale "Lato" 8) (scale "Lato" 40)) "the size doesn't matter")
    (is (= 1.0 (scale "Noto Emoji" 12)) "a font without letters")
    (is (= (scale "Lato" 12) (scale (font/resolve-font "Lato" :plain 9) 12)) "a java.awt.Font")))

(defn- measured
  "Natural size `[w h]` of label `content` in the default theme; `box` - its item box or `nil`."
  [content & [box]]
  (measure/call-with-scratch-canvas
   :high (fn [c] (let [^Vec2 s (measure/natural-size (merge {:kind :label :role :title} content) {:canvas c :theme theme/default-theme :box box})]
                   [(.x s) (.y s)]))))

(deftest formula-size-test
  (testing "the drawn formula grows with the scale of its font"
    (let [width (fn [font] (first (measured {:text (plot/math "x+y+z+x+y+z") :font font :size 40 :inset 0})))]
      (is (< 1.03 (/ (double (width "DejaVu Sans Mono")) (width "Lato")) 1.07) "1.16 / 1.11"))))

;; titles: position

(defn- title-and-panels
  "`[title-edges panel-edges]` of built plot `p` - `[left right]` of the title item and of its main panels."
  [p]
  (let [built (plot/build p size)
        items (get-in built [:layout :items])
        edges (fn [boxes] [(apply min (map :x boxes)) (apply max (map #(+ (long (:x %)) (long (:w %))) boxes))])
        main? (fn [{:keys [id]}] (or (= :panel id) (and (vector? id) (= :panel (first id)))))]
    [(edges (map :box (filter #(= :title (:id %)) items))) (edges (map :box (filter main? items)))]))

(deftest title-position-test
  (doseq [[case-name p] {"single" scatter-plot
                         "flipped" (assoc scatter-plot :flip true)
                         "iso" (assoc scatter-plot :aspect :iso :mapping {:x :x :y (comp #(/ (double %) 1000.0) :y)})
                         "legend" (assoc-in scatter-plot [:mapping :color] :g)
                         "margins" (assoc scatter-plot :margins (zipmap [:top :right :bottom :left] (repeat {:charts [(chart/histogram)]})))
                         "one facet" (-> scatter-plot (assoc :data (filter #(= "a" (:g %)) rows)) (assoc-in [:mapping :facet] :g))
                         "facets" (assoc-in scatter-plot [:mapping :facet] :g)
                         "facet grid" (update scatter-plot :mapping assoc :facet-col :g :facet-row :h)
                         "facets with margins" (-> scatter-plot (assoc-in [:mapping :facet] :h) (assoc :margins {:left {:charts [(chart/histogram)]} :right {:charts [(chart/histogram)]}}))
                         "no axes" (assoc scatter-plot :scales {:x {:axis false} :y {:axis false}})}]
    (let [[title panels] (title-and-panels (assoc p :labels {:title "Title"}))]
      (is (= panels title) case-name)))
  (testing "the title is above a top margin"
    (let [items (into {} (map (juxt :id :box)) (get-in (plot/build (assoc scatter-plot :margins {:top {:charts [(chart/histogram)]}} :labels {:title "T"}) size) [:layout :items]))
          {:keys [y h]} (:title items)]
      (is (<= (+ (long y) (long h)) (long (:y (:top-margin items)))))))
  (testing "over an arrangement and a custom grid: the whole width"
    (let [title-box (fn [p] (some #(when (= :title (:id %)) (:box %)) (get-in (plot/build p size) [:layout :items])))]
      (is (= [10 480] ((juxt :x :w) (title-box (assoc (plot/arrange [scatter-plot scatter-plot] {:columns 2}) :labels {:title "T"})))) "inside the plot margin")
      (is (= [0 500] ((juxt :x :w) (title-box {:custom-grid {:columns [{:size [:flexible]}] :rows [{:size [:flexible]}] :items []} :labels {:title "T"}})))))))

(defn- ink-columns
  "`[first last]` columns with red ink in the title's box of plot `p`, relative to the box's left and right edges."
  [p]
  (let [{:keys [x y w h]} (grid/item-box (:layout (plot/build p size)) :title)
        ^BufferedImage img (plot/render-image p size)
        red? (fn [i j] (let [v (.getRGB img (int i) (int j))] (> (- (bit-and (bit-shift-right v 16) 0xff) (bit-and v 0xff)) 100)))
        columns (filter (fn [i] (some #(red? i %) (range (long y) (+ (long y) (long h))))) (range (.getWidth img)))]
    [(- (long (first columns)) (long x)) (- (long (last columns)) (+ (long x) (long w)))]))

(deftest title-alignment-test
  (let [titled (fn [title] (assoc scatter-plot :labels {:title (merge {:text "HHH" :size 20 :color :red} title)}))]
    (testing "aligned text starts and ends at the panel's edges (an H has a side bearing of about 2 px)"
      (is (<= 0 (first (ink-columns (titled {:align [:left :middle]}))) 3))
      (is (<= -4 (second (ink-columns (titled {:align [:right :middle]}))) 0)))
    (testing "the default is centred"
      (let [[left right] (ink-columns (titled {}))] (is (<= (abs (+ left right)) 2))))
    (testing "a background keeps the inset"
      (is (<= 12 (first (ink-columns (titled {:align [:left :middle] :inset 12 :background :white}))) 15))
      (is (<= 0 (first (ink-columns (titled {:align [:left :middle] :inset 12 :background :none}))) 3) ":none is no background"))
    (testing "over facets the text is flush too"
      (let [[left] (ink-columns (assoc-in (titled {:align [:left :middle] :inset 12}) [:mapping :facet] :g))]
        (is (<= 0 left 3))))
    (testing "over an arrangement, a custom grid and legends the text keeps its inset"
      (doseq [[case-name p] {"arrange" (plot/arrange [scatter-plot scatter-plot] {:columns 2})
                             "custom grid" {:custom-grid {:columns [{:size [:flexible]}] :rows [{:size [:flexible]}] :items []}}
                             "legend-only" (-> scatter-plot (assoc-in [:mapping :color] :g) (assoc :legend-only true))}
              :let [[left] (ink-columns (merge p (select-keys (titled {:align [:left :middle] :inset 12}) [:labels])))]]
        (is (<= 12 left 15) case-name))))
  (testing "only unrotated flush labels lose the side inset"
    (let [[w h] (measured {:text "ab"}) [fw fh] (measured {:text "ab" :flush true})]
      (is (= [(- w 8.0) h] [fw fh]))
      (is (= [h w] (measured {:text "ab" :flush true :rotation 90}))))))

;; titles: fitting

(defn- fitted
  "Title text `t` fitted to `length` pixels, shrunk first; `over` - more content keys."
  [t length & [over]]
  (measure/call-with-scratch-canvas
   :high #(label/fitted-label (merge {:kind :label :role :title :text t} over) {:length (double length) :wrap true :shrink-first true}
                              {:canvas % :theme theme/default-theme})))

(def ^:private sentence "a plot title of several words to be fitted")

(deftest shrink-first-test
  (let [natural (first (measured {:text sentence}))
        least (first (measured {:text sentence :size 10}))
        lines (fn [c] (count (str/split-lines (str (:text c)))))]
    (testing "a title exactly as long as its room is unchanged, a pixel longer it shrinks"
      (is (nil? (:size (fitted sentence natural))))
      (is (= [15.0 1] ((juxt (comp double :size) lines) (fitted sentence (dec natural))))))
    (testing "it stays on one line down to the least size"
      (is (= [10.0 1] ((juxt (comp double :size) lines) (fitted sentence least)))))
    (testing "then it wraps, at the least size"
      (is (= [10.0 2] ((juxt (comp double :size) lines) (fitted sentence (dec least)))))
      (is (= (str/split sentence #" ") (str/split (:text (fitted sentence (dec least))) #"\s+")) "no word lost"))
    (testing "then it is cut"
      (let [c (fitted (apply str (repeat 60 "word")) 100)]
        (is (str/ends-with? (:text c) "…"))
        (is (<= (first (measured c)) 100.0))))
    (testing "no room at all leaves the ellipsis; an empty title stays empty"
      (is (= "…" (:text (fitted "word" 0))))
      (is (= "" (:text (fitted "" 0)))))
    (testing "a title smaller than the least size isn't enlarged"
      (is (= 6.0 (double (:size (fitted sentence 100 {:size 6}))))))
    (testing "formulas are kept whole"
      (let [c (fitted "the decay $N_0 e^{-\\lambda t}$ of a sample over a long time" 120)]
        (is (some text/formula? (apply concat (text/text-lines (:text c) false))))
        (is (<= (first (measured c)) 120.0))))))

(deftest shrunk-fits-test
  (testing "a label shrunk above the least size fits: its inset, which doesn't shrink, is counted"
    (doseq [length (range 200 280 3)
            :let [c (fitted sentence length {:inset 20})]
            :when (> (double (:size c 14)) 10.0)]
      (is (<= (first (measured c)) length) (str length))
      (is (= sentence (:text c)) "neither wrapped nor cut"))))

(deftest title-in-plot-test
  (let [title-height (fn [p] (:h (some #(when (= :title (:id %)) (:box %)) (get-in (plot/build p size) [:layout :items]))))
        titled (fn [t] (assoc scatter-plot :labels {:title t}))
        long-title (str/join " " (repeat 6 sentence))]
    (testing "a wrapped title gets the rows it needs"
      (is (< (long (title-height (titled "T"))) (long (title-height (titled long-title))))))
    (testing "titles over an arrangement are fitted too"
      (is (< (long (title-height (assoc (plot/arrange [scatter-plot]) :labels {:title "T"})))
             (long (title-height (assoc (plot/arrange [scatter-plot]) :labels {:title long-title}))))))
    (testing "a legend-only plot keeps its title over the legends"
      (is (some? (plot/render-image (assoc scatter-plot :mapping {:x :x :y :y :color :g} :legend-only true :labels {:title "Groups"}) size))))
    (testing "an axis title still wraps before it shrinks"
      (let [text (str sentence " " sentence)
            {:keys [w h]} (grid/item-box (:layout (plot/build (assoc scatter-plot :labels {:x text}) size)) :x-title)
            [least-width] (measured {:role :axis-title :text text :size 8})
            [_ two-lines] (measured {:role :axis-title :text "a\nb"})]
        (is (<= least-width w) "shrunk it would fit on one line")
        (is (== two-lines h) "two lines at the role's size")))))

(deftest licence-files-test
  (doseq [path (conj (vals (font/bundled-fonts "Lato")) "fonts/LICENSE-Lato.txt")]
    (is (some? (io/resource path)) path)))
