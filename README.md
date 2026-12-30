<p align="center">
  <img src="img/logo.png" alt="cljplot2 logo: the word cljplot2 drawn as a scatter plot with density margins"/>
</p>

# cljplot2

A plotting library for Clojure: plots are plain maps of data, mappings and charts, built and rendered by functions.

- Pure JVM: renders `BufferedImage`s and image files, no browser or JavaScript.
- Built on [fastmath](https://github.com/generateme/fastmath) (statistics, distributions, layouts),
  [wadogo](https://github.com/scicloj/wadogo) (scales), [clojure2d](https://github.com/Clojure2D/clojure2d)
  (drawing, colours) and [malli](https://github.com/metosin/malli) (validated options with readable errors).
- [Charts](#gallery): scatter, line, bar, histogram, density, box, violin, ribbon, smooth, heatmaps, 2D fields and contours,
  Q-Q / P-P, treemap, sunburst, circle packing, waffle, Venn, networks, dendrograms, chord, arc and sankey diagrams,
  and more; facets, polar coordinates, margins, multiplots.
- LaTeX formulas in any text (titles, axes, legends, labels); a default palette checked for colour vision
  deficiencies.

## Install

There's no release yet; a snapshot is on [Clojars](https://clojars.org/org.clojars.generateme/cljplot2):

```clojure
org.clojars.generateme/cljplot2 {:mvn/version "0.1.0-SNAPSHOT"}        ; deps.edn
[org.clojars.generateme/cljplot2 "0.1.0-SNAPSHOT"]                     ; project.clj
```

or a fixed commit through a git coordinate in `deps.edn`:

```clojure
io.github.generateme/cljplot2 {:git/sha "ac8e8e0c1e41c3c0461a43cb6f83337f0c17a917"}
```

cljplot2 depends on SNAPSHOT versions of fastmath (`3.0.0-alpha10-SNAPSHOT`), clojure2d (`1.5.0-alpha3-SNAPSHOT`) and
wadogo (`1.1.0-alpha2-SNAPSHOT`), all on Clojars.

## Example

```clojure
(require '[cljplot2.core :as plot]
         '[cljplot2.chart :as chart])

(def data
  (for [series ["sin" "cos"]
        x (range 0 6.3 0.1)]
    {:x x :y ((if (= series "sin") Math/sin Math/cos) x) :series series}))

(-> {:data data
     :mapping {:x :x :y :y :color :series}
     :charts [(chart/line) (chart/scatter)]
     :labels {:title "Hello, cljplot2"}}
    (plot/render-image {:width 600 :height 350})
    (plot/save "example.png"))
```

<p align="center">
  <img src="img/example.png" alt="the example: sin and cos lines with points, coloured by series"/>
</p>

## Gallery

A picture opens its example in the book, with the code and the data's source; its name opens the reference section with
every option.

<!-- gallery:start -->

**Points and lines**

| [<img src="img/gallery/scatter.png" width="176" alt="Bubble chart of Seattle's daily temperatures, coloured by wind and sized by rain">](https://generateme.github.io/cljplot2/galleries.cljplot.html#bubble-chart) | [<img src="img/gallery/line.png" width="176" alt="Growth of fifty chicks as grey lines, one highlighted in red">](https://generateme.github.io/cljplot2/use_cases.evolution.html#highlighting-one-line) | [<img src="img/gallery/stacked-area.png" width="176" alt="Stacked areas of mean chick weight per diet">](https://generateme.github.io/cljplot2/use_cases.evolution.html#stacked-area) | [<img src="img/gallery/annotations.png" width="176" alt="Line of US unemployment with recessions as grey bands">](https://generateme.github.io/cljplot2/use_cases.evolution.html#annotations) |
| :---: | :---: | :---: | :---: |
| [Scatter plots](https://generateme.github.io/cljplot2/reference.charts_points_lines.html#scatter-plots)<br>[example](https://generateme.github.io/cljplot2/galleries.cljplot.html#bubble-chart) | [Line charts](https://generateme.github.io/cljplot2/reference.charts_points_lines.html#line-charts)<br>[example](https://generateme.github.io/cljplot2/use_cases.evolution.html#highlighting-one-line) | [Stacked areas](https://generateme.github.io/cljplot2/reference.charts_points_lines.html#line-charts)<br>[example](https://generateme.github.io/cljplot2/use_cases.evolution.html#stacked-area) | [Annotations](https://generateme.github.io/cljplot2/reference.charts_annotations.html#rectangles)<br>[example](https://generateme.github.io/cljplot2/use_cases.evolution.html#annotations) |

**Bars and time**

| [<img src="img/gallery/bar.png" width="176" alt="Mirrored stacked bars of votes for and against eight proposals">](https://generateme.github.io/cljplot2/use_cases.ranking.html#mirrored-bars) | [<img src="img/gallery/polar.png" width="176" alt="Radial plot of six values as slices of different radius">](https://generateme.github.io/cljplot2/galleries.vega.html#radial-plot) | [<img src="img/gallery/candlestick.png" width="176" alt="Candlestick chart of a stock's daily prices in June and July 2009">](https://generateme.github.io/cljplot2/galleries.vega.html#candlestick-chart) | [<img src="img/gallery/acf.png" width="176" alt="Autocorrelations and partial autocorrelations of a moving average series">](https://generateme.github.io/cljplot2/galleries.cljplot.html#acf-and-pacf) |
| :---: | :---: | :---: | :---: |
| [Bar charts](https://generateme.github.io/cljplot2/reference.charts_bars.html#bar-charts)<br>[example](https://generateme.github.io/cljplot2/use_cases.ranking.html#mirrored-bars) | [Polar coordinates](https://generateme.github.io/cljplot2/reference.scales_axes_coords.html#coordinates)<br>[example](https://generateme.github.io/cljplot2/galleries.vega.html#radial-plot) | [Candlesticks](https://generateme.github.io/cljplot2/reference.charts_points_lines.html#candlestick-charts)<br>[example](https://generateme.github.io/cljplot2/galleries.vega.html#candlestick-chart) | [Autocorrelation](https://generateme.github.io/cljplot2/reference.builders_series.html#autocorrelation-plots)<br>[example](https://generateme.github.io/cljplot2/galleries.cljplot.html#acf-and-pacf) |

**Groups**

| [<img src="img/gallery/box.png" width="176" alt="Box plots of barley yield by site, grouped by year">](https://generateme.github.io/cljplot2/use_cases.distribution.html#grouped-boxplot) | [<img src="img/gallery/violin.png" width="176" alt="Violins with boxes of barley yield by site, with sample sizes">](https://generateme.github.io/cljplot2/use_cases.distribution.html#violin-with-a-box-and-sample-sizes) | [<img src="img/gallery/beeswarm.png" width="176" alt="Beeswarm of Les Misérables characters by group">](https://generateme.github.io/cljplot2/galleries.vega.html#beeswarm-plot) | [<img src="img/gallery/ridgeline.png" width="176" alt="Ridgelines of daily maximum temperature by month, filled with a gradient">](https://generateme.github.io/cljplot2/use_cases.distribution.html#gradient-fill) |
| :---: | :---: | :---: | :---: |
| [Box plots](https://generateme.github.io/cljplot2/reference.charts_per_level.html#box-plots)<br>[example](https://generateme.github.io/cljplot2/use_cases.distribution.html#grouped-boxplot) | [Violin plots](https://generateme.github.io/cljplot2/reference.charts_per_level.html#violin-plots)<br>[example](https://generateme.github.io/cljplot2/use_cases.distribution.html#violin-with-a-box-and-sample-sizes) | [Beeswarm plots](https://generateme.github.io/cljplot2/reference.charts_per_level.html#beeswarm-plots)<br>[example](https://generateme.github.io/cljplot2/galleries.vega.html#beeswarm-plot) | [Ridgelines](https://generateme.github.io/cljplot2/reference.charts_one_variable.html#density-curves)<br>[example](https://generateme.github.io/cljplot2/use_cases.distribution.html#gradient-fill) |

**Distributions and fits**

| [<img src="img/gallery/histogram.png" width="176" alt="Histogram of IMDB film ratings with their mean as a red line">](https://generateme.github.io/cljplot2/galleries.vega.html#histogram-with-a-global-mean-overlay) | [<img src="img/gallery/margins.png" width="176" alt="Scatter plot of iris sepals with density curves in the margins">](https://generateme.github.io/cljplot2/use_cases.distribution.html#marginal-density) | [<img src="img/gallery/qq.png" width="176" alt="Q-Q plot of Old Faithful eruptions after short and long waits">](https://generateme.github.io/cljplot2/galleries.cljplot.html#q-q-plot) | [<img src="img/gallery/function.png" width="176" alt="Gaussian process fit with confidence bands and a formula in its title">](https://generateme.github.io/cljplot2/galleries.cljplot.html#gaussian-process) |
| :---: | :---: | :---: | :---: |
| [Histograms](https://generateme.github.io/cljplot2/reference.charts_one_variable.html#histograms)<br>[example](https://generateme.github.io/cljplot2/galleries.vega.html#histogram-with-a-global-mean-overlay) | [Margins](https://generateme.github.io/cljplot2/reference.facets_arrange.html#margins)<br>[example](https://generateme.github.io/cljplot2/use_cases.distribution.html#marginal-density) | [Q-Q plots](https://generateme.github.io/cljplot2/reference.charts_one_variable.html#q-q-plots)<br>[example](https://generateme.github.io/cljplot2/galleries.cljplot.html#q-q-plot) | [Function curves](https://generateme.github.io/cljplot2/reference.charts_fitted_curves.html#function-curves)<br>[example](https://generateme.github.io/cljplot2/galleries.cljplot.html#gaussian-process) |

**Grids and fields**

| [<img src="img/gallery/heatmap.png" width="176" alt="Heatmap of airline passengers by month and year">](https://generateme.github.io/cljplot2/use_cases.evolution.html#time-heatmap) | [<img src="img/gallery/hexbin.png" width="176" alt="Two clusters of random points counted in hexagons">](https://generateme.github.io/cljplot2/galleries.cljplot.html#hexbin) | [<img src="img/gallery/contour.png" width="176" alt="Filled contours of a volcano's heights">](https://generateme.github.io/cljplot2/galleries.vega.html#volcano-contours) | [<img src="img/gallery/complex.png" width="176" alt="Domain colouring of a complex rational function">](https://generateme.github.io/cljplot2/galleries.cljplot.html#a-complex-function) |
| :---: | :---: | :---: | :---: |
| [Heatmaps](https://generateme.github.io/cljplot2/reference.charts_bins_fields.html#heatmaps)<br>[example](https://generateme.github.io/cljplot2/use_cases.evolution.html#time-heatmap) | [2D bins](https://generateme.github.io/cljplot2/reference.charts_bins_fields.html#d-bins)<br>[example](https://generateme.github.io/cljplot2/galleries.cljplot.html#hexbin) | [Contours](https://generateme.github.io/cljplot2/reference.charts_bins_fields.html#contour-lines)<br>[example](https://generateme.github.io/cljplot2/galleries.vega.html#volcano-contours) | [Complex functions](https://generateme.github.io/cljplot2/reference.data_fields.html#domain-colouring)<br>[example](https://generateme.github.io/cljplot2/galleries.cljplot.html#a-complex-function) |

**Many variables**

| [<img src="img/gallery/pairs.png" width="176" alt="Scatter-plot matrix of iris measurements by species">](https://generateme.github.io/cljplot2/use_cases.correlation.html#scatter-plot-matrix-by-group) | [<img src="img/gallery/correlogram.png" width="176" alt="Correlations of car measurements as ellipses and pies">](https://generateme.github.io/cljplot2/use_cases.correlation.html#correlation-glyphs) | [<img src="img/gallery/parallel.png" width="176" alt="Parallel coordinates of four penguin measurements by species">](https://generateme.github.io/cljplot2/galleries.vega.html#parallel-coordinate-plot) | [<img src="img/gallery/surface.png" width="176" alt="3D surface of a volcano with its contour lines above">](https://generateme.github.io/cljplot2/galleries.lattice.html#fig-13.7-contours-on-a-wireframe) |
| :---: | :---: | :---: | :---: |
| [Scatter-plot matrices](https://generateme.github.io/cljplot2/reference.facets_arrange.html#scatter-plot-matrix)<br>[example](https://generateme.github.io/cljplot2/use_cases.correlation.html#scatter-plot-matrix-by-group) | [Correlograms](https://generateme.github.io/cljplot2/reference.charts_pairwise.html#correlation-cells)<br>[example](https://generateme.github.io/cljplot2/use_cases.correlation.html#correlation-glyphs) | [Parallel coordinates](https://generateme.github.io/cljplot2/reference.charts_multivariate_3d.html#parallel-coordinates)<br>[example](https://generateme.github.io/cljplot2/galleries.vega.html#parallel-coordinate-plot) | [3D surfaces](https://generateme.github.io/cljplot2/reference.charts_multivariate_3d.html#d-surfaces)<br>[example](https://generateme.github.io/cljplot2/galleries.lattice.html#fig-13.7-contours-on-a-wireframe) |

**Parts and sets**

| [<img src="img/gallery/treemap.png" width="176" alt="Treemap of world population by continent and country">](https://generateme.github.io/cljplot2/use_cases.part_of_a_whole.html#annotated-treemap) | [<img src="img/gallery/pack.png" width="176" alt="Packed circles of regions, subregions and countries">](https://generateme.github.io/cljplot2/use_cases.part_of_a_whole.html#several-levels) | [<img src="img/gallery/sunburst.png" width="176" alt="Sunburst of the flare library's packages and classes by size">](https://generateme.github.io/cljplot2/galleries.vega.html#sunburst) | [<img src="img/gallery/venn.png" width="176" alt="Venn diagrams of words shared by two and by three artists">](https://generateme.github.io/cljplot2/use_cases.part_of_a_whole.html#two-and-three-sets) |
| :---: | :---: | :---: | :---: |
| [Treemaps](https://generateme.github.io/cljplot2/reference.charts_shares_sets.html#treemaps)<br>[example](https://generateme.github.io/cljplot2/use_cases.part_of_a_whole.html#annotated-treemap) | [Circle packing](https://generateme.github.io/cljplot2/reference.charts_shares_sets.html#circle-packing)<br>[example](https://generateme.github.io/cljplot2/use_cases.part_of_a_whole.html#several-levels) | [Sunbursts](https://generateme.github.io/cljplot2/reference.charts_shares_sets.html#icicles-and-sunbursts)<br>[example](https://generateme.github.io/cljplot2/galleries.vega.html#sunburst) | [Venn diagrams](https://generateme.github.io/cljplot2/reference.charts_shares_sets.html#venn-diagrams)<br>[example](https://generateme.github.io/cljplot2/use_cases.part_of_a_whole.html#two-and-three-sets) |

**Networks and flows**

| [<img src="img/gallery/network.png" width="176" alt="Network of Les Misérables characters appearing together">](https://generateme.github.io/cljplot2/use_cases.flow.html#node-colour-size-by-degree) | [<img src="img/gallery/chord.png" width="132" alt="Chord diagram of migration between world regions">](https://generateme.github.io/cljplot2/use_cases.flow.html#colours-gaps-order-and-weak-links) | [<img src="img/gallery/sankey.png" width="176" alt="Sankey diagram of UK energy flows in 2050">](https://generateme.github.io/cljplot2/use_cases.flow.html#sankey-diagram-node-and-link-colours) | [<img src="img/gallery/alluvial.png" width="176" alt="Alluvial diagram of Titanic passengers and crew by class, sex, age and survival">](https://generateme.github.io/cljplot2/use_cases.flow.html#alluvial-diagram) |
| :---: | :---: | :---: | :---: |
| [Networks](https://generateme.github.io/cljplot2/reference.builders_graphs.html#networks)<br>[example](https://generateme.github.io/cljplot2/use_cases.flow.html#node-colour-size-by-degree) | [Chord diagrams](https://generateme.github.io/cljplot2/reference.builders_graphs.html#chord-diagrams)<br>[example](https://generateme.github.io/cljplot2/use_cases.flow.html#colours-gaps-order-and-weak-links) | [Sankey diagrams](https://generateme.github.io/cljplot2/reference.builders_graphs.html#sankey-diagrams)<br>[example](https://generateme.github.io/cljplot2/use_cases.flow.html#sankey-diagram-node-and-link-colours) | [Alluvial diagrams](https://generateme.github.io/cljplot2/reference.builders_graphs.html#alluvial-diagrams)<br>[example](https://generateme.github.io/cljplot2/use_cases.flow.html#alluvial-diagram) |

**Trees and panels**

| [<img src="img/gallery/dendrogram.png" width="132" alt="Circular dendrogram of cars in three coloured clusters">](https://generateme.github.io/cljplot2/use_cases.flow.html#from-clustering-coloured-clusters-circular) | [<img src="img/gallery/clustered-heatmap.png" width="176" alt="Heatmap of car measurements ordered by clustering, with dendrograms">](https://generateme.github.io/cljplot2/use_cases.flow.html#clustered-heatmap) | [<img src="img/gallery/edge-bundle.png" width="176" alt="Class imports of the flare library as bundled curves in a circle">](https://generateme.github.io/cljplot2/use_cases.flow.html#hierarchical-edge-bundling) | [<img src="img/gallery/facets.png" width="176" alt="Chick growth in a panel per diet, all other chicks in grey">](https://generateme.github.io/cljplot2/use_cases.evolution.html#small-multiples-with-the-others-greyed) |
| :---: | :---: | :---: | :---: |
| [Dendrograms](https://generateme.github.io/cljplot2/reference.builders_trees.html#dendrograms)<br>[example](https://generateme.github.io/cljplot2/use_cases.flow.html#from-clustering-coloured-clusters-circular) | [Clustered heatmaps](https://generateme.github.io/cljplot2/reference.builders_trees.html#clustered-heatmaps)<br>[example](https://generateme.github.io/cljplot2/use_cases.flow.html#clustered-heatmap) | [Edge bundles](https://generateme.github.io/cljplot2/reference.builders_trees.html#edge-bundles)<br>[example](https://generateme.github.io/cljplot2/use_cases.flow.html#hierarchical-edge-bundling) | [Facets](https://generateme.github.io/cljplot2/reference.facets_arrange.html#facet-panels)<br>[example](https://generateme.github.io/cljplot2/use_cases.evolution.html#small-multiples-with-the-others-greyed) |

<!-- gallery:end -->

The [reference](https://generateme.github.io/cljplot2/reference.intro.html) has more: waffle charts, UpSet plots, radar
and horizon charts, bullet charts, arc diagrams, node-link trees, ...

## Documentation

The book: <https://generateme.github.io/cljplot2/>.

The reference, from its [Overview](https://generateme.github.io/cljplot2/reference.intro.html), has four parts:
Concepts (data and mapping, types, aesthetics and legends, scales and coordinates, facets, theme, errors), Charts
(ten chapters by what they show), Builders and Data functions - every option with its examples.

Use cases after the
[R Graph Gallery](https://r-graph-gallery.com/) and [data-to-viz](https://www.data-to-viz.com/):

- [Distribution](https://generateme.github.io/cljplot2/use_cases.distribution.html)
- [Correlation](https://generateme.github.io/cljplot2/use_cases.correlation.html)
- [Ranking](https://generateme.github.io/cljplot2/use_cases.ranking.html)
- [Part of a whole](https://generateme.github.io/cljplot2/use_cases.part_of_a_whole.html)
- [Evolution](https://generateme.github.io/cljplot2/use_cases.evolution.html)
- [Flow](https://generateme.github.io/cljplot2/use_cases.flow.html)
- [Colours](https://generateme.github.io/cljplot2/use_cases.colors.html)

Galleries:

- [Lattice](https://generateme.github.io/cljplot2/galleries.lattice.html) - the figures of Deepayan Sarkar's
  *Lattice: Multivariate Data Visualization with R*
- [Vega](https://generateme.github.io/cljplot2/galleries.vega.html) - the examples of the Vega-Lite and Vega galleries
- [cljplot](https://generateme.github.io/cljplot2/galleries.cljplot.html) - examples of the
  [original library](https://github.com/generateme/cljplot) (Q-Q / P-P, ACF, vector fields, complex functions, ...)

Every public function has a docstring; namespaces: `cljplot2.core` (build, render, builders), `cljplot2.chart`
(charts), `cljplot2.data.*` (row and layout functions).

## Development

```shell
clojure -M:test     # tests
clojure -M:check    # reflection and boxed-math warnings
clojure -M:demo     # demo images to results/ (and the logo to img/)
clojure -M:gallery  # the gallery above: img/gallery/ and its tables, from the notebooks
clojure -M:clay     # the book into docs/
```

## License

Copyright © GenerateMe and contributors.

Developed with the support of an LLM (Anthropic's Claude) - design, code, tests and documentation were reviewed
by the author.

Distributed under the [Eclipse Public License 2.0](LICENSE).

The bundled fonts (`resources/fonts/`) keep their own licences:

- Lato (the default font) - SIL Open Font License 1.1, see [LICENSE-Lato.txt](resources/fonts/LICENSE-Lato.txt);
- DejaVu Sans Mono - Bitstream Vera Fonts licence, DejaVu changes in the public domain, see
  [LICENSE-DejaVu.txt](resources/fonts/LICENSE-DejaVu.txt);
- Noto Emoji - SIL Open Font License 1.1, see [LICENSE-NotoEmoji.txt](resources/fonts/LICENSE-NotoEmoji.txt).

LaTeX formulas are typeset by the [JLaTeXMath](https://github.com/opencollab/jlatexmath) dependency (GPL 2.0 with
the Classpath Exception); its Greek and Cyrillic font jars, GPL without the exception, are excluded.
