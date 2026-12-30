(ns cljplot2.readme-gallery
  "The README's gallery: the book's own plots ([[picks]]), found in the notebooks by page and heading, redrawn at gallery
  size into [[image-dir]], and the README's tables showing them ([[with-gallery]]). Both come from the one list
  [[rows]].

  CLI: `clojure -M:gallery` after a change of [[rows]] or of a picked notebook plot. REPL: `(render!)`."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [cljplot2.core :as plot]
            [notebook-utils :as nu]))

(def image-dir "Directory of the gallery's images; it holds nothing else." "img/gallery")

(def ^:private readme-path "README.md")

(def ^:private book-url "https://generateme.github.io/cljplot2/")

(def ^:private default-size "Drawn `[width height]` of a pick without a `:size`, pixels." [400 300])

(def ^:private shown-height "Height of every image in the README, pixels; its width keeps the drawn proportions." 135)

(def rows
  "The gallery's rows in README order: `[row-name picks]`. A pick is a map:

  - `:file` - the image's file name without `.png`,
  - `:title` - its caption, linked to `:reference`,
  - `:alt` - the alt text: the chart and its data,
  - `:page`, `:heading` - the book page and the anchor of the heading its plot is under, the example's link,
  - `:plot` - which plot under the heading, counted from 0 (default 0),
  - `:reference` - `<page>#<anchor>` of the reference section describing the chart,
  - `:size` - drawn `[width height]` in pixels (default 400 x 300)."
  [["Points and lines"
    [{:file "scatter" :title "Scatter plots" :alt "Bubble chart of Seattle's daily temperatures, coloured by wind and sized by rain"
      :page "galleries.cljplot" :heading "bubble-chart" :reference "reference.charts_points_lines#scatter-plots"}
     {:file "line" :title "Line charts" :alt "Growth of fifty chicks as grey lines, one highlighted in red"
      :page "use_cases.evolution" :heading "highlighting-one-line" :reference "reference.charts_points_lines#line-charts"}
     {:file "stacked-area" :title "Stacked areas" :alt "Stacked areas of mean chick weight per diet"
      :page "use_cases.evolution" :heading "stacked-area" :reference "reference.charts_points_lines#line-charts"}
     {:file "annotations" :title "Annotations" :alt "Line of US unemployment with recessions as grey bands"
      :page "use_cases.evolution" :heading "annotations" :reference "reference.charts_annotations#rectangles"}]]
   ["Bars and time"
    [{:file "bar" :title "Bar charts" :alt "Mirrored stacked bars of votes for and against eight proposals"
      :page "use_cases.ranking" :heading "mirrored-bars" :reference "reference.charts_bars#bar-charts"}
     {:file "polar" :title "Polar coordinates" :alt "Radial plot of six values as slices of different radius"
      :page "galleries.vega" :heading "radial-plot" :reference "reference.scales_axes_coords#coordinates"}
     {:file "candlestick" :title "Candlesticks" :alt "Candlestick chart of a stock's daily prices in June and July 2009"
      :page "galleries.vega" :heading "candlestick-chart" :reference "reference.charts_points_lines#candlestick-charts"}
     {:file "acf" :title "Autocorrelation" :alt "Autocorrelations and partial autocorrelations of a moving average series"
      :page "galleries.cljplot" :heading "acf-and-pacf" :reference "reference.builders_series#autocorrelation-plots"}]]
   ["Groups"
    [{:file "box" :title "Box plots" :alt "Box plots of barley yield by site, grouped by year"
      :page "use_cases.distribution" :heading "grouped-boxplot" :reference "reference.charts_per_level#box-plots"}
     {:file "violin" :title "Violin plots" :alt "Violins with boxes of barley yield by site, with sample sizes"
      :page "use_cases.distribution" :heading "violin-with-a-box-and-sample-sizes"
      :reference "reference.charts_per_level#violin-plots"}
     {:file "beeswarm" :title "Beeswarm plots" :alt "Beeswarm of Les Misérables characters by group"
      :page "galleries.vega" :heading "beeswarm-plot" :reference "reference.charts_per_level#beeswarm-plots"}
     {:file "ridgeline" :title "Ridgelines" :alt "Ridgelines of daily maximum temperature by month, filled with a gradient"
      :page "use_cases.distribution" :heading "gradient-fill" :reference "reference.charts_one_variable#density-curves"}]]
   ["Distributions and fits"
    [{:file "histogram" :title "Histograms" :alt "Histogram of IMDB film ratings with their mean as a red line"
      :page "galleries.vega" :heading "histogram-with-a-global-mean-overlay"
      :reference "reference.charts_one_variable#histograms"}
     {:file "margins" :title "Margins" :alt "Scatter plot of iris sepals with density curves in the margins"
      :page "use_cases.distribution" :heading "marginal-density" :reference "reference.facets_arrange#margins"}
     {:file "qq" :title "Q-Q plots" :alt "Q-Q plot of Old Faithful eruptions after short and long waits"
      :page "galleries.cljplot" :heading "q-q-plot" :plot 1 :reference "reference.charts_one_variable#q-q-plots"}
     {:file "function" :title "Function curves" :alt "Gaussian process fit with confidence bands and a formula in its title"
      :page "galleries.cljplot" :heading "gaussian-process" :reference "reference.charts_fitted_curves#function-curves"}]]
   ["Grids and fields"
    [{:file "heatmap" :title "Heatmaps" :alt "Heatmap of airline passengers by month and year"
      :page "use_cases.evolution" :heading "time-heatmap" :reference "reference.charts_bins_fields#heatmaps"}
     {:file "hexbin" :title "2D bins" :alt "Two clusters of random points counted in hexagons"
      :page "galleries.cljplot" :heading "hexbin" :reference "reference.charts_bins_fields#d-bins"}
     {:file "contour" :title "Contours" :alt "Filled contours of a volcano's heights"
      :page "galleries.vega" :heading "volcano-contours" :reference "reference.charts_bins_fields#contour-lines"}
     {:file "complex" :title "Complex functions" :alt "Domain colouring of a complex rational function"
      :page "galleries.cljplot" :heading "a-complex-function" :reference "reference.data_fields#domain-colouring"}]]
   ["Many variables"
    [{:file "pairs" :title "Scatter-plot matrix" :alt "Scatter-plot matrix of iris measurements by species"
      :page "use_cases.correlation" :heading "scatter-plot-matrix-by-group" :size [600 450]
      :reference "reference.facets_arrange#scatter-plot-matrix"}
     {:file "correlogram" :title "Correlograms" :alt "Correlations of car measurements as ellipses and pies"
      :page "use_cases.correlation" :heading "correlation-glyphs" :size [600 450]
      :reference "reference.charts_pairwise#correlation-cells"}
     {:file "parallel" :title "Parallel coordinates" :alt "Parallel coordinates of four penguin measurements by species"
      :page "galleries.vega" :heading "parallel-coordinate-plot"
      :reference "reference.charts_multivariate_3d#parallel-coordinates"}
     {:file "surface" :title "3D surfaces" :alt "3D surface of a volcano with its contour lines above"
      :page "galleries.lattice" :heading "fig-13.7-contours-on-a-wireframe"
      :reference "reference.charts_multivariate_3d#d-surfaces"}]]
   ["Parts and sets"
    [{:file "treemap" :title "Treemaps" :alt "Treemap of world population by continent and country"
      :page "use_cases.part_of_a_whole" :heading "annotated-treemap" :reference "reference.charts_shares_sets#treemaps"}
     {:file "pack" :title "Circle packing" :alt "Packed circles of regions, subregions and countries"
      :page "use_cases.part_of_a_whole" :heading "several-levels" :reference "reference.charts_shares_sets#circle-packing"}
     {:file "sunburst" :title "Sunbursts" :alt "Sunburst of the flare library's packages and classes by size"
      :page "galleries.vega" :heading "sunburst" :reference "reference.charts_shares_sets#icicles-and-sunbursts"}
     {:file "venn" :title "Venn diagrams" :alt "Venn diagrams of words shared by two and by three artists"
      :page "use_cases.part_of_a_whole" :heading "two-and-three-sets" :reference "reference.charts_shares_sets#venn-diagrams"}]]
   ["Networks and flows"
    [{:file "network" :title "Networks" :alt "Network of Les Misérables characters appearing together"
      :page "use_cases.flow" :heading "node-colour-size-by-degree" :reference "reference.builders_graphs#networks"}
     {:file "chord" :title "Chord diagrams" :alt "Chord diagram of migration between world regions"
      :page "use_cases.flow" :heading "colours-gaps-order-and-weak-links" :size [450 450]
      :reference "reference.builders_graphs#chord-diagrams"}
     {:file "sankey" :title "Sankey diagrams" :alt "Sankey diagram of UK energy flows in 2050"
      :page "use_cases.flow" :heading "sankey-diagram-node-and-link-colours"
      :reference "reference.builders_graphs#sankey-diagrams"}
     {:file "alluvial" :title "Alluvial diagrams" :alt "Alluvial diagram of Titanic passengers by class, sex, age and survival"
      :page "use_cases.flow" :heading "alluvial-diagram" :reference "reference.builders_graphs#alluvial-diagrams"}]]
   ["Trees and panels"
    [{:file "dendrogram" :title "Dendrograms" :alt "Circular dendrogram of cars in three coloured clusters"
      :page "use_cases.flow" :heading "from-clustering-coloured-clusters-circular" :plot 1 :size [450 450]
      :reference "reference.builders_trees#dendrograms"}
     {:file "clustered-heatmap" :title "Clustered heatmaps" :alt "Heatmap of car measurements ordered by clustering, with dendrograms"
      :page "use_cases.flow" :heading "clustered-heatmap" :reference "reference.builders_trees#clustered-heatmaps"}
     {:file "edge-bundle" :title "Edge bundles" :alt "Class imports of the flare library as bundled curves in a circle"
      :page "use_cases.flow" :heading "hierarchical-edge-bundling" :size [600 450]
      :reference "reference.builders_trees#edge-bundles"}
     {:file "facets" :title "Facets" :alt "Chick growth in a panel per diet, all other chicks in grey"
      :page "use_cases.evolution" :heading "small-multiples-with-the-others-greyed"
      :reference "reference.facets_arrange#facet-panels"}]]])

(def picks "Every pick of [[rows]], in README order." (vec (mapcat second rows)))

(defn- drawn-size
  "Drawn `[width height]` of `pick`, pixels."
  [pick]
  (get pick :size default-size))

;; ## Plots of the notebooks

(defn page-sections
  "The source of the book page `page` (`<folder>.<file>`, the notebook `notebooks/<folder>/<file>.clj`) cut at its headings:
  `[anchor source]` each, the anchor as in the book; the part before the first heading has anchor `nil`."
  [page]
  (let [source (slurp (io/file "notebooks" (str (str/replace page "." "/") ".clj")))]
    (map (fn [part] [(some->> (re-find #"\A;; #+ (.+)" part) second (#'nu/heading-anchor)) part])
         (str/split source #"(?m)^(?=;; #+ )"))))

(defn- page-plots
  "Evaluates the book page `page` without drawing: `{anchor [[plot options] ...]}` - the arguments of its
  `plot/render-image` calls under each heading, in order."
  [page]
  (let [[[_ ns-source] & sections] (page-sections page)
        page-ns (load-string (str ns-source "\n*ns*"))
        plots (atom {})]
    (doseq [[anchor source] sections]
      (with-redefs [plot/render-image (fn [p & [options]] (swap! plots update anchor (fnil conj []) [p options]) nil)]
        (binding [*ns* page-ns] (load-string source))))
    @plots))

(defn- picked-plot
  "`[plot options]` of `pick` among `plots` (page -> its [[page-plots]]), the options with the pick's size. Throws `ex-info`
  `{:key :pick :value pick}` when its heading has no such plot."
  [plots {:keys [page heading] index :plot :or {index 0} :as pick}]
  (if-let [[p options] (get-in plots [page heading index])]
    [p (merge options (zipmap [:width :height] (drawn-size pick)))]
    (throw (ex-info (str "No plot " index " under the heading " (pr-str heading) " of the page " page ".")
                    {:key :pick :value pick}))))

;; ## README

(defn- page-link
  "The published book's address of `page` at the heading `anchor`."
  [page anchor]
  (str book-url page ".html#" anchor))

(defn- image-path [{:keys [file]}] (str image-dir "/" file ".png"))

(defn- image-cell
  [{:keys [alt page heading] :as pick}]
  (let [[width height] (drawn-size pick)]
    (format "[<img src=\"%s\" width=\"%d\" alt=\"%s\">](%s)"
            (image-path pick) (quot (* shown-height width) height) alt (page-link page heading))))

(defn- caption-cell
  [{:keys [title page heading reference]}]
  (let [[reference-page anchor] (str/split reference #"#")]
    (format "[%s](%s) · [example](%s)" title (page-link reference-page anchor) (page-link page heading))))

(defn- row-table
  "A gallery row as Markdown: its name, then a table of the images over their captions."
  [[row-name row-picks]]
  (let [line #(str "| " (str/join " | " %) " |")]
    (str/join "\n" [(str "**" row-name "**") ""
                    (line (map image-cell row-picks))
                    (line (repeat (count row-picks) ":---:"))
                    (line (map caption-cell row-picks))])))

(defn with-gallery
  "The README text `readme` with the tables of [[rows]] between its lines `<!-- gallery:start -->` and
  `<!-- gallery:end -->`, everything else unchanged. Throws `ex-info` `{:key :readme}` when a marker is missing."
  [readme]
  (if-let [[_ before after] (re-matches #"(?s)(.*<!-- gallery:start -->\n).*(<!-- gallery:end -->\n.*)" readme)]
    (str before "\n" (str/join "\n\n" (map row-table rows)) "\n\n" after)
    (throw (ex-info "README.md has no gallery markers." {:key :readme}))))

;; ## Rendering

(defn render!
  "Draws every pick into [[image-dir]], deletes the other files there and writes the README's gallery. Nothing is written
  when a pick isn't found or doesn't draw. Returns the images' paths."
  []
  (let [readme (with-gallery (slurp readme-path))
        plots (into {} (map (juxt identity page-plots)) (distinct (map :page picks)))
        chosen (mapv #(picked-plot plots %) picks)
        images (mapv (fn [[p options]] (plot/render-image p options)) chosen)
        paths (mapv image-path picks)]
    (io/make-parents (first paths))
    (doseq [^java.io.File f (.listFiles (io/file image-dir)) :when (not (some #{(str image-dir "/" (.getName f))} paths))]
      (io/delete-file f))
    (dorun (map plot/save images paths))
    (spit readme-path readme)
    paths))

(defn -main []
  (try (println (count (render!)) "images in" image-dir)
       (finally (shutdown-agents))))
