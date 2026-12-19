# ripr-vis

Interactive visualisations of reverse information projection (RIPr) fits and
their branch-and-bound certification, driven by
[`ripr`](https://github.com/fleverest/ripr). This repository holds two
things:

## The `riprvis` R package

Visualisations of what `ripr` computes: a reverse information projection
fitted step by step, then the branch-and-bound bound on its largest null
expectation. Each view has two verbs: a `vis_*()` htmlwidget for exploring
(step slider, play, hover read-outs; self-contained, no CDN), and a `plot_*()`
base-graphics plot of pre-specified steps as small multiples, for print.

| view | widget | static |
|---|---|---|
| the null's parts and the alternative's atoms | `vis_problem()` | `plot_problem()` |
| the fit, step by step | `vis_fit()` | `plot_fit(x, steps = )` |
| the bound, iteration by iteration | `vis_bound()` | `plot_bound(x, at = )` |
| KL and gap traces of several runs | `vis_compare()` | `plot_compare()` |

```r
library(ripr)
library(riprvis)

fam <- gaussian_location_family(d = 2L)
null <- null_model(
  fam,
  polytope_region(vertices = rbind(c(-1, -1), c(1.5, -0.5), c(0, 1.5)))
)
Q <- fam(finite_dist(
  atoms = rbind(c(2.5, 1.5), c(-2, 1), c(0.5, -2.5)),
  weights = c(0.4, 0.3, 0.3)
))
state <- ripr_init(
  Q,
  null,
  engine = gh_engine(12L),
  control = ripr_control(snapshot = "all")
) |>
  sfw_step(times = 3L, record_gap = TRUE)

vis_fit(state)                          # explore
plot_fit(state, steps = c(0, 1, 2))     # print

nodes <- bound_sup_trace(likelihood(Q) / likelihood(fam(state@mixing)), null)
vis_bound(nodes)
plot_bound(nodes, at = c(0, 5, 30))
```

**What is drawn.** The field is `g(theta) = E_theta[Q / P]`, the null
expectation of the likelihood ratio of the alternative to the current mixture,
on a log scale in a diverging palette: red above 1, blue below, neutral at 1,
washed out off the null. The fit is an e-variable once the field is at most 1
over the null. A fit view adds the level `g = 1`, the mixture's atoms (area
proportional to weight), the oracle's point and, for `sfw_step()`, each
atom's slide: where it started, where it went, and the atom just added. A
bound view shows the partition at an iteration, live cells coloured by their
upper bound on the same palette, pruned cells grey, the best value found, and
the window between bound and attained value closing.

**Geometry.** The view follows the parameter space, not the family. One
parameter (gamma, Poisson, negative binomial, binomial): `theta` across,
`g(theta)` as a curve on a log axis, the null's parts as bands, the palette on
a strip at the foot of the curve, the bound's intervals as steps above it. Two
parameters (Gaussian mean, the log-odds of a three-category multinomial,
products of two one-parameter families): the plane. The three-category
multinomial in its `probabilities` chart: the ternary simplex.

**Framing.** Axis ranges cover every vertex of the null's parts, the
alternative's atoms and the fitted atoms, with padding; unbounded parts are
clipped to the frame and left open where they continue. `xlim` and `ylim`
override. The fit and the bound of a problem with a bounded null get the same
frame; `frame = ` takes another view's payload to force it.

**Payloads.** `riprvis_payload()` builds the plain list a view draws (frame,
parts, atoms, fields, all computed in R). Saved with `saveRDS()`, it redraws
with the `vis_*()` or `plot_*()` verb of its kind without `ripr` installed.
The field costs one `ripr::expectation_at()` per grid point per step, so
build the payload once (`n` sets the grid, `steps` the snapshots) and draw
from it. In Shiny, `riprvisOutput()` and `renderRiprvis()` serve every view.

```r
# install.packages("remotes")
remotes::install_github("fleverest/ripr")     # for computing new payloads
remotes::install_github("fleverest/ripr-vis")
```

See `vignette("riprvis")` for worked examples, and
`system.file("examples", "app.R", package = "riprvis")` for a Shiny app.

## The slide deck

Ten revealjs slides (`search-slides.qmd`) driven by live `ripr` runs. Two
multinomial examples, each stated, fitted, then certified -- the first also
fitted several other ways, for comparison -- and a Gaussian example with an
unbounded polyhedral null, stated and fitted:

1. The plurality problem
2. Fitting the projection (plurality)
3. Certifying the fit (plurality)
4. Comparing the oracle rules (plurality, Frank–Wolfe against Li–Barron)
5. Comparing Frank–Wolfe variants (plurality: direction sets by step sizes)
6. The medial-triangle problem
7. Fitting the projection (medial)
8. Certifying the fit (medial)
9. The cup problem
10. Fitting the projection (cup)

View the slides on the
[GitHub Pages site](https://fleverest.github.io/ripr-vis).
