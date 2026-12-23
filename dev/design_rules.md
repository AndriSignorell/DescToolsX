
# Package Suite — Design Rules & Architecture

Scope: DescToolsX · lumen · pharos · bedrock · alloy · pons · swissValet · helvetia  
Version: 0.7.12  
Maintainer: Andri Signorell

---

# 1. Project Philosophy

DescToolsX is the conceptual successor to DescTools and follows these guiding principles:

- API-consistent and predictable
- Methodologically transparent
- Defensive-programming-oriented
- CRAN-clean
- Clearly structured, with engine, interface, and resolver separated

Overall style goal: DescToolsX should feel like `survival`, `boot`, or `stats` — a statistical framework, not a historically grown toolbox.

**Core principle:**  
Consistency > Perfection  
Base-R compatibility > stylistic purity

---

# 2. Architecture

## 2.1 Separation of Layers

Each method family follows this structure:

```text
Interface → Resolver → Engine → Recycle Layer
```

Example for `binomCI`:

```text
binomCI()
 ├── .resolveMethod()
 ├── .recycleApply()
 └── .binomCI_engine()
      ├── .binomCI.wilson()
      ├── .binomCI.jeffreys()
      └── ...
```

## 2.2 Recycling Framework

- Vectorization is handled exclusively via `.recycleApply()`
- No implicit recycling inside engines
- Engines operate on scalar cases
- The interface guarantees consistent lengths

### Vectorization Contract

- The interface guarantees vectorization
- Engines must never expect vectors
- Recycling is centralized

## 2.3 No Metaprogramming Hacks

Forbidden:

- `eval(parse())`
- unnecessary string evaluation
- dynamic function construction

Allowed:

- clean function dispatch tables
- explicit `switch` / lookup tables
- clearly documented resolvers

## 2.4 Imports vs. Depends

- `Depends` only for the R version
- Packages via `Imports`
- No unnecessary namespace pollution

**Exception: DescToolsX** has bedrock, pharos and lumen in `Depends`.
`library(DescToolsX)` is the entry point of the suite and makes their
functions available as well. The exception is closed: no other suite
package attaches another one.

`Depends` attaches for the user; it does not replace the imports. Code in
DescToolsX still declares what it uses (`@importFrom`, or `pkg::fun()`),
because DescToolsX may be loaded without being attached
(`DescToolsX::desc()`, or through the `Imports` of alloy).

*Decided 2026-12-07.*

---

# 3. Naming Rules

## 3.1 Functions and API

### 3.1.1 General

| Layer | Style | Example |
|---|---|---|
| Exported functions | lowerCamelCase | `fitModel()` |
| Internal functions | `.lowerCamelCase` | `.computeWeights()` |
| Helper functions | `.prefix` | `.checkInput()` |
| Engines | `.familyEngine` | `.binomCI_engine()` |
| Exported framework helpers | `.lowerCamelCase` | `.applyParFromDots()` (see below) |
| Classes | PascalCase | `LinearModel` |
| Datasets | PascalCase | `Kunden`, `Messdaten`, `RawData` |
| Model objects | lowerCamelCase | `fit`, `modKunden`, `regOut` |
| User-visible strings | kebab-case | `"log-scale"` |

**Abgrenzung Datensätze vs. `match.arg`-Enums:** Die "Datensätze → PascalCase"-Regel
gilt für eigenständige Objekte, die per Namen referenziert werden (`data(RawData)`,
`Kunden`). Sobald ein String stattdessen als Wert eines Parameters über
`match.arg()` aus einer geschlossenen Liste ausgewählt wird (z. B. Palettennamen
in `pal(name = ...)`, Methodennamen wie `method = c("rgb", "hsv")`), zählt er als
User-visible string im Sinne von §3.1.1 und folgt **kebab-case**, nicht PascalCase
— unabhängig davon, ob die zugrunde liegenden Werte selbst wie ein kleiner
Datensatz aussehen (z. B. ein benannter Farbvektor).

**Enum values that name a result element.** Where the value selects an
element of the returned object and that element carries the same name, the
value follows the rule for return names (§3.4 Return Values), not
kebab-case: `ordAssocs(which = "tauB")` returns `res$tauB`,
`pseudoRSq(which = "McFadden")` returns `res["McFadden"]`,
`sphericityEps(method = "gg")` returns `eps["gg"]`. One spelling for value
and element keeps `res[[which]]` valid; two spellings would need a
translation table in every such function. (Decided 2026-10-05.)


S3 methods never receive an X suffix and remain base-compliant:

```r
print.PercTable
plot.Desc.numeric
lines.Lc
```

**Dots in exported names.** Apart from S3 methods, a dot appears in an
exported name in exactly two cases:

- *Coercion generics* `as.<Class>` that are real S3 generics with methods
  (`as.CI` with `as.CI.matrix`, `as.CI.data.frame`, ...), mirroring
  `as.data.frame`. A plain coercion function is `asXxx` (`asBinary`); a
  predicate is always `isXxx` (`isCI`, `isDate`), never `is.Xxx`.
- *Exported framework helpers* with a leading dot: the graphics helpers of
  `pharos` listed in §9.2 (`.withGraphicsState()`, `.applyParFromDots()`,
  `.resolveTitle()`, `.marTop()`, `.marginLines()`, `.drawGrid()`,
  `.drawBox()`). They are exported so that plot functions in other suite
  packages can use them, and keep the dot because they are not user API.
  No other package exports dot-prefixed functions.

#### 3.1.1.1 Exporting S3 Methods Callable From Other Packages

**Problem:** roxygen2 detects functions named `generic.class` (e.g.
`plot.Desc.table`) as S3 methods via naming convention. For such a
function, `@export` and `@exportS3Method` are **not additive** - roxygen2
picks one registration mode and writes only `S3method(generic, class)` to
`NAMESPACE`, never an additional `export(generic.class)` entry, no matter
which combination of the two tags is tried. This is true even when both
tags are present on the same function.

**Symptom:** `plot(obj)` works fine within the defining package (and for
anyone calling it via plain `UseMethod` dispatch, since R's S3 dispatch
searches the registered `S3method()` table regardless of export status).
But another package that calls the method **by name**, unqualified (e.g.
`plot.Desc.table(x, ...)` inside a wrapper like `plot.Desc.qq`), fails
with `could not find function "plot.Desc.table"` - even after
`@importFrom otherPkg plot.Desc.table` - because the symbol was never
actually exported, only registered as an S3 method.

**Fix:** add an explicit `@rawNamespace` line to force the export, on top
of `@exportS3Method` for the dispatch registration:

```r
#' @exportS3Method
#' @rawNamespace export(plot.Desc.table)
plot.Desc.table <- function(x, ...) { ... }
```

This produces both `NAMESPACE` lines:

```
S3method(plot, Desc.table)
export(plot.Desc.table)
```

**When this applies:** any `plot.Desc.*`/`print.Desc.*`/etc. method that
(a) lives in `pharos` (or another helper package) rather than in
`DescToolsX` where the class itself is defined, **and** (b) is called by
unqualified name from `DescToolsX` code rather than purely through
`UseMethod` dispatch. Methods only ever reached via `plot(obj)` dispatch
do not need the `@rawNamespace` line - plain `@export` (or
`@exportS3Method`) is sufficient there.

### 3.1.2 Naming Across R and C++ (Rcpp Integration)

**Goal:**  
Clear, consistent, and immediately recognizable separation between:

- R code, which is user/API-oriented
- C++ code, which is the algorithmic implementation / performance layer

#### R: User-facing and internal

| Layer | Style |
|---|---|
| API | lowerCamelCase |
| Internal | .lowerCamelCase |
| Dispatch | .familyDispatch |
| Engine, optional R-side | .familyEngine |
| Helper | .prefix |

#### C++ / Rcpp

| Layer | Style |
|---|---|
| C++ functions | snake_case |
| Files | snake_case.cpp |

R wrappers act as bridges and also use snake_case:

```r
between_num <- function(...) {
  .Call(between_num_engine, ...)
}
```

## 3.2 Function Classification and X Suffix

The X suffix marks an exported function whose natural name is already
taken by an existing function.

**Collision set:** `base`, `stats`, `graphics`, `utils` — and `dplyr`,
because the suite is routinely loaded next to it (`recodeX`, `renameX`,
`coalesceX`).

**What counts as taken.** A name is taken if it is identical to an existing
one, or differs from it only in the case of the whole word: `iqr` against
`stats::IQR`, hence `iqrX`. An internal capital makes a name of its own:
`combN`, `crossProd`, `strSplit` and `strTrim` stand next to `combn`,
`crossprod`, `strsplit` and `strtrim` without X. R is case-sensitive, the
two never mask each other, and the camelCase spelling is the suite's own
reading of the name. (Narrowed 2026-10-05; before, any difference in case
counted.)

**Collision → lowercase + X:**

```text
meanX       medianX     modeX       sdX
varX        madX        iqrX        rangeX
quantileX   scaleX      sortX       rankX
sampleX     revX        splitX      appendX
setNamesX   strX        splineX     recodeX
renameX     coalesceX
```

**No collision → no X**, however close the measure is to one that has it:

```text
coefVar     gmean       hmean       skew        kurt
mae         mse         rmse        mape        smape
percentRank
```

Rules:

- No X without a collision, no collision without X (`pharos::polygon`
  masks `graphics::polygon` and becomes `polygonX`). Two names are exempt,
  and the list is closed:
  - `desc()` keeps its name although `dplyr::desc()` exists. It is the
    main function of DescToolsX and the name users know from DescTools.
  - An add-in wrapper in swissValet is named `x` + the function it wraps.
    `xStrX()` wraps `strX()`; its X belongs to the wrapped name.
- No all-caps spelling: `madX`, not `MADX`
- X is used when the natural name is taken, whatever the function that
  holds it does: `meanX` extends `mean()`, while `modeX` is the statistical
  mode and has nothing to do with `base::mode()` (the storage mode). The
  term belongs to statistics; R happens to use it for something else.
- Where an established name avoids the collision without X, it takes
  precedence: `lcm()` would mask `graphics::lcm` (a layout unit), and the
  pair is `GCD` / `LCM` (see the abbreviation list below), not `gcd` /
  `lcmX`.

Do not use X for:

- Tests
- CI functions
- Transformations without collision

**Confidence intervals → `baseNameCI`, no X unless there is a collision:**

```text
meanCI      medianCI    varCI       sdCI
quantileCI  binomCI     poissonCI   rateCI
```

**Named tests and procedures → lowerCamelCase, no X:**

Tests generally do not collide with base and represent named statistical procedures. Therefore, the X suffix is omitted.

```r
# correct
jarqueBeraTest()
bartelsRankTest()
shapiroFranciaTest()

# incorrect
ShapiroFranciaTest()
AndersonDarlingTest()
```

Eponyms are written out and carry no possessive: `breuschPaganTest`,
`lillieforsTest`, `hotellingT2Test`, `vanDerWaerdenTest`. Acronyms that are
themselves the established name of the test stay: `adfTest`, `kpssTest`,
`dscfTest`.

**Transformations and utilities → lowercase, no X**, except when colliding with base:

```text
winsorize    roundTo    cutAge    cutQ
sortX        rankX      sampleX   # with X because of base collision
```

**Plot functions → lowerCamelCase with plot prefix, no X:**

```text
plotQQ       plotECDF     plotCorr
plotPairs    plotViolin   plotBar
```

**Special rule: established abbreviations**

Only the abbreviations on this list keep their capitals inside a name:

- CI (confidence interval)
- QQ (quantile-quantile)
- XY (a pair of coordinates)
- ECDF
- SE (standard error)
- AD (Anderson-Darling)
- GCD, LCM (as whole function names)

Every other acronym follows lowerCamelCase like an ordinary word: `Rgb`,
`Hsv`, `Url`, `Html`, `Sas`, `Knn`.

```text
meanCI      plotQQ      plotXY      plotECDF    meanSE      pAD
cmykToRgb   escapeHtml  toHtmlTable imputeKnn
```

The list is closed. A new entry is a rule change, not a local decision;
that is what keeps the rule checkable in one line.

## 3.3 Argument Names

**(A) Preserve Base-R argument names unchanged** — these intentionally keep the dot:

```text
na.rm       conf.level      xlab    ylab    xlim    ylim
```

**(B) New arguments → lowerCamelCase:**

```text
groupSize   nPoints         showLegend    maxIter
```

Counts take the prefix `n` (`nBins`, `nPoints`, `nGroups`, `nDigits`), never
`num`.

**(C) Do not introduce new dot-separated names** — the dot is reserved exclusively for legacy/base-R conventions:

```r
# incorrect
group.size
max.iter
```

**(D) Consistent terminology throughout the package** — one concept, one name:

```text
x         for vector input, and for input that may be of several classes
y         second vector
data      for data frames (data sets); not df or dataset
m         for a matrix in matrix algebra
fit       for a fitted model
ref       for observed values a prediction is compared with; not obs or resp
groups    not grp or grouping
weights   not w or weightVec
```

See also the core vocabulary.

**(E) Boolean arguments**

Boolean arguments follow established R conventions (paired, ordered, exact,
...). `verbose` is reserved for progress messages (§10.5).
Prefixes such as is*, has*, show* are permitted but not required.


**(F) Control terminology**

Do not use numeric terms such as `tol`, `eps`, or `precision` if the argument actually controls user-facing behavior, such as formatting or display boundaries.

Prefer semantic names such as:

```text
threshold
cutoff
limit
```

**(G) Output Representation, Return-control arguments**

When a function supports multiple mutually exclusive output
representations, use an `output` argument with enumerated character
options rather than Boolean switches.

Preferred pattern:

```r
output = c("value", "index")
```

Examples:

```r
closest(x, 3.1, output = "value")
closest(x, 3.1, output = "index")
```

This pattern is preferred because it:

- scales naturally when additional output representations are added
- produces clearer error messages via `match.arg()`
- avoids Boolean API proliferation
- improves readability and discoverability
- makes the API self-documenting

Avoid Boolean arguments for mutually exclusive output formats.

Incorrect:

```r
idx          = TRUE
returnIndex  = TRUE
returnList   = TRUE
asMatrix     = TRUE
```

`output` also selects the **amount** of output, with a fixed vocabulary:
`"default"`, `"reduced"`, `"extended"`. See §10.

Boolean `return*`, `keep*`, or `drop*` arguments remain appropriate
when they control independent optional output components rather than
exclusive output modes. They add or keep an accessory (names, the call,
attributes); they do not ask for more results. `returnSE = TRUE` is an
amount and therefore `output = "extended"`.

Examples:


```r
returnNames      = TRUE
returnCall       = FALSE
keepAttributes   = TRUE
dropUnusedLevels = FALSE
```

Conceptual distinction:

| Type | Purpose | Example |
|---|---|---|
| `output` | select one output representation | `output = "index"` |
| `output` | select the amount of output (§10) | `output = "extended"` |
| `return*` | optionally add an accessory | `returnNames = TRUE` |
| `keep*` / `drop*` | modify retained structure | `dropNA = TRUE` |

**Exception — `log`:** The `log` argument on density functions
(`d`-prefixed distribution functions, e.g. `dnorm`, `dtri`, `dextreme`)
stays a plain Boolean (`log = FALSE`), never an `output` enum. This
matches base R's own `d`/`p`/`q`/`r` convention throughout (`dnorm`,
`dbinom`, `dpois`, ...) and every distribution-function page in the
suite; introducing an enum here would break with an extremely
well-established, universally expected R idiom for no real gain.



**(H) Argument Naming **

Use argument names that communicate the **role** of the object, 
not merely its storage type.

### General Principles

- Use short, conventional names where their meaning is universally understood.
- Prefer consistency across the package over local optimization.
- Follow established R conventions whenever they are clear and widely adopted.

### Recommended Names

| Object type | Preferred name |
|-------------|----------------|
| Numeric vector, factor, table, generic object | `x` |
| Second object of same type | `y` |
| Matrix | `m` |
| Data frame | `data` |
| Formula | `formula` |
| Model fit object (`lm`, `glm`, `coxph`, etc.) | `fit` |
| User-supplied function that is applied | `FUN` |
| Function that is inspected, not applied | `fun` |

### Examples

Good:

```r
meanCI(x)
corCI(x, y)

fit <- lm(y ~ x)

coefCI(fit)
pseudoRSq(fit)
vif(fit)

model.frame(formula, data)
```

Avoid:

```r
coefCI(x)
vif(mod)
breuschPaganTest(lm_fit)
pseudoRSq(model_object)
```

### `FUN` and `fun`

`FUN` is a function the caller hands over to be called: `bootCI(FUN = )`,
`plotFacet(FUN = )`. `fun` is a function that is the object of the
operation: `funArgs(fun)` lists its arguments, `funCalls(fun)` the calls in
its body. The capitals of `FUN` follow `apply()`; they are not a general
licence.

### Capitals as argument names

An argument name is written in capitals in three cases only:

- `FUN` (above) and `R`, the number of resamples (§13.6);
- the mathematical symbols `N` (population size), `S` (covariance matrix)
  and `X` (design matrix), where the function documents a formula in which
  the quantity carries that symbol: `hyperCI(N)`, `sphericityEps(S)`,
  `leCessieTest(X)`. Lowercase would collide with the meaning the same
  letters have everywhere else (`n` the sample size, `x` the data);
- inherited names that are passed on (`MARGIN`, §3.4).

Everything else follows lowerCamelCase, abbreviations included:
`breslowDayTest(oddsRatio = )`, not `OR`; `tOne(tests = )`, not `TEST`.
(Decided 2026-10-05.)

### Scope of `fit`

`fit` is used wherever a fitted model is the only admissible input, plot
functions included: `plotBinnedResid(fit)`, `plotCalibration(fit)`. S3
generics keep `x` as their dispatch argument (`cParam(x, ...)`,
`varImp(x, ...)`), and so do functions that also accept raw data.

### Prediction and observation

Functions that compare predictions with observations take them as
`(x, ref)`: `x` is the prediction, the score or the fitted model, `ref`
the observed values.

```r
mae(x, ref)
cStat(x, ref)
brierScore(x, ref)
```

The order is part of the contract. Both arguments are numeric vectors of
the same length, so a swapped pair does not fail; it computes something
else.

### Rationale

For raw data, `x` and `y` are concise and familiar. For fitted models, `fit` immediately signals that a model object is expected and aligns with common usage throughout the R ecosystem:

```r
fit <- lm(y ~ x)

coef(fit)
predict(fit)
residuals(fit)
fitted(fit)
```

Using `fit` consistently improves readability and reduces ambiguity compared with alternatives such as `x`, `mod`, `model`, `lm_fit`, or `glm_fit`.


**(I) Argument matching & signature design **

R's partial argument matching cannot be disabled, but signatures can be
designed so it never bites.

**Rules**

1. **No prefix families in signatures.** Never expose two or more formals
   sharing a common prefix that is itself a plausible argument name
   (e.g. `cex.axis` + `cex.names` → `cex=` errors with
   "matches multiple formal arguments", as in `barplot()`).
   Worse than the error is the silent case: a prefix matching exactly
   *one* formal the caller did not intend.

2. **Route generic par-parameters through the dots.** Apart from the two
   or three key visual parameters a function declares explicitly (§6.1),
   graphics parameters (`las`, `mar`, `cex.axis`, ...) are not formals;
   they pass via `...` to `.applyParFromDots()` / `plot()` / `points()`.
   The dots never partially match, so no collisions arise.

   Two kinds of functions take the parameters from the dots without
   `.applyParFromDots()`. A function that computes its page layout itself
   picks the ones that define it out by name and hands the rest on
   (`plotFacet()`: `mar`, `oma`, `cex`; everything else goes to `FUN`). An
   annotation helper that adds to an existing plot (`polarGrid()`,
   `colLegend()`) keeps the few it needs as formals: applying the theme's
   `par` values there would change everything drawn afterwards.

3. **List arguments instead of prefixed formals.** Substructure goes
   into a single list argument (`qqline = list(col=, lty=)`), never
   into `qqline.col`, `qqline.lty`, ... formals.

   *Value or list.* Where the substructure belongs to an argument that
   already carries a value, the argument takes either the bare value or a
   list holding the value and its details:

   ```r
   plotMosaic(tab, labels = "p")
   plotMosaic(tab, labels = list("p", cex = 0.7, digits = 0))

   plotTreemap(x, groups = grp)
   plotTreemap(x, groups = list(grp, area = list(border = "black")))

   colLegend("right", labels = list(1:5, adj = "center"),
             title = list("Scale", adj = 0))
   ```

   In the list the value stands under a documented element name (`type`,
   `by`, `text`) or as the one unnamed element, the idiom of
   `title(main = list("text", cex = 1.5))`. The text of a label or title
   is always the element `text` (`plotTreemap()`, `colLegend()`,
   `plotWeb()`). An unknown element is an error: a mistyped name must not
   disappear. The resolver is `.valueSpec()` in
   pharos. Where the list configures a drawn element (§6.3), a property of
   that element is an ordinary entry:
   `plotFacet(strip = list(labels = vars, bg = "grey80"))`.

4. **Formals stand before the dots.** Placing options after `...` to
   force exact matching was tried and dropped (2026-10): no function
   followed it consistently, and a mistyped option name then falls
   silently into the dots. Partial matches are caught by the test setting
   below instead. See §4.4.

**Development setting**

Every package sets in its test helper (`tests/testthat/helper.R`)

```r
options(warnPartialMatchArgs = TRUE, warnPartialMatchAttr = TRUE,
        warnPartialMatchDollar = TRUE)
```

so that partial matches of arguments, attributes and list elements
surface as warnings in the tests.

**Attributes are read with `exact = TRUE`.** `attr()` matches partially
by default: in helvetia, `attr(map, "themakart")` returned the attribute
`themakartBase` of a derived map and undid the distinction between a map
and the map it was derived from. Every `attr(x, name)` that reads an
attribute the package sets itself is written
`attr(x, name, exact = TRUE)`. The same holds for `$` on lists whose
names are not fixed: use `[[`, which does not match partially.


## 3.4 Inherited Argument Names — Exemption List

Argument names inherited from base-R functions or established third-party
packages are exempt from the lowerCamelCase rule and are kept exactly as
they appear in the source package. Do not rename them.

### Base R / stats

These names are passed through via `...` or explicitly forwarded and must
not be renamed:

```text
na.rm           # almost all stats functions
na.action       # lm, glm, model.frame
na.last         # sort, order
conf.level      # t.test, prop.test, binom.test
sig.level       # power.*
lower.tail      # p* / q* distribution functions
log.p           # p* / q* distribution functions
var.equal       # t.test
paired          # t.test
ties.method     # rank
decreasing      # sort
use.names       # sapply, setNames
fixed           # grep, sub, gsub
perl            # grep, sub, gsub
ignore.case     # grep, grepl, sub, gsub
strict.width    # format
dig.lab         # cut, formatC
right           # cut
include.lowest  # cut
ordered_result  # cut
list.len        # str
all.x           # merge
all.y           # merge
by.x            # merge
by.y            # merge
ncp             # d/p/q/r distribution functions
df              # d/p/q/r distribution functions (degrees of freedom)
alternative     # t.test, wilcox.test
mu              # t.test, wilcox.test
p.adjust.method # pairwise.t.test
use             # cor
useNA           # table
MARGIN          # apply
endrule         # runmed
subdivisions    # integrate
datax           # qqnorm
xname           # curve
newdata         # predict
maxColorValue   # rgb
stringsAsFactors # data.frame
width.cutoff    # deparse
envir           # assign, eval
```

### abind package

Arguments forwarded to `abind::abind()` retain their original names:

```text
rev.along
new.names
force.array
make.names
use.anon.names
use.first.dimnames
hier.names
use.dnns
```

### Other third-party packages

```text
null  nullname  estimated          # goftest::ad.test
breakpos  bgcol  breakcol  brw     # plotrix::axis.break
maxiter                            # rootSolve::uniroot.all
mlen  distn  largest               # evd
vcov.                              # lmtest, car
```

Inherited enum *values* are kept as well: `"closest.topleft"` (pROC),
`"TM"` (gld), the values of `p.adjust.methods`.

### Re-exports

Functions re-exported from another package keep their name and their whole
signature: `abind`, `Surv`, `coxph`.

### Rule

Two kinds of inherited names are kept.

1. **Shared vocabulary.** Names every R user reads without thinking are
   used suite-wide, whether or not the value is passed on: `na.rm`,
   `na.action`, `conf.level`, `sig.level`, `alternative`, `mu`, `paired`,
   `var.equal`, `lower.tail`, `log.p`, `ncp`, `df`, `decreasing`,
   `na.last`, `ties.method`, `vcov.` (a covariance matrix or a function
   that computes one, the convention of lmtest and sandwich), and the
   graphics labels of §3.3 (A).
2. **Forwarded names.** Every other name on the lists above is kept
   exactly when the argument is passed on unchanged, via `...` or
   explicitly, to the function it comes from.

If the function implements the role itself, the argument is a new one and
follows lowerCamelCase (§3.3), even where a base-R function has an argument
for the same purpose: `fm(bigMark = )` formats on its own and is not
`big.mark`; a function that hands the value to `grepl()` keeps
`ignore.case`.

The criterion is checkable: a forwarded name must reach a call whose
callee has a formal of that name.


## 3.4 Return Values

Output is part of the API and must be strictly consistent.

**Rule:** names that `stats` has established for inference are adopted
unchanged; everything new is lowerCamelCase without dots. `conf.level` is
therefore not an exception but an instance of the rule.

| Meaning | Argument | Return component |
|---|---|---|
| Confidence level | `conf.level` | attribute `conf.level` |
| Significance level | `sig.level` | – |
| p-value | – | `p.value` |
| Test statistic | – | `statistic` |
| Degrees of freedom | `df` (`df1`, `df2`) | `parameter` (htest), otherwise `df` |
| Point estimate | – | `estimate` (htest), `est` (CI vector, §5.6) |
| Interval bounds | – | `conf.int` (htest), `lci` / `uci` (CI vector, §5.6) |

```r
# correct - an htest keeps the stats names, so print.htest() and
# broom::tidy() work unchanged
list(statistic = 2.1, parameter = c(df = 12), p.value = 0.03,
     estimate = c(mean = 4.2), conf.int = c(0.1, 0.5))

# correct - new names in lowerCamelCase
list(nObs = 120, accLci = 0.81, accUci = 0.93)

# incorrect - renames an established name
list(pValue = 0.03, testStatistic = 2.1)

# incorrect - new name with a dot
list(n.obs = 120, acc.lci = 0.81)
```

**Result matrices** (post-hoc tests, pairwise comparisons) use the same
vocabulary for their columns: `diff`, `lci`, `uci`, `p.value`. Column names
carry no spaces.

**Compound new names** that contain an established one are new names and
follow lowerCamelCase: `accPValue`, not `acc.p.value`.

"Estimator" is the rule, "estimate" the value: `estimator` is an argument
(§3.5), `estimate` / `est` a result.

*Status: adopted 2026-10-04. Supersedes the earlier version, which
prescribed `pValue` and `testStatistic` and thereby renamed two names that
every `htest` carries.*

### Exception: column names of data tables

The lowerCamelCase rule applies to components of returned *objects*
(lists, htest, CI vectors, attributes). It does not apply to the
**columns of data tables** that a data package returns as its data
model, such as the registers and statistics of `helvetia`. Their
columns are written in `snake_case` with a type suffix:

| Suffix | Type | Example |
|---|---|---|
| `_id` | identifier | `gem_id`, `kanton_id` |
| `_x` | text | `gem_x`, `noas_x_de` |
| `_c` | code | `kanton_c`, `sex_c`, `mutation_type_c` |
| `_n` | number | `jahr_n`, `age_n`, `ch_n` |
| `_d` | date | `stand_d`, `mutation_d` |
| `_l` | logical | `age_open_l`, `split_l` |

Rationale: these names follow the attribute conventions of the
databases the data come from and are joined with, which traditionally do
not distinguish case and therefore use `snake_case`; the suffix carries
the type, which `gemId` would lose. A column name is part of a data
contract that outlives any single function.

Consequences:

- Every column of such a table carries a suffix, coordinates included
  (`x_n`, `y_n`); a unit belongs into the name before the suffix
  (`area_ha_n`).
- Administrative tables of the same package that are not part of the data
  model, such as `cacheList()`, follow the general rule (`sizeMb`).
- Arguments stay lowerCamelCase (§3.3) and may differ from the column
  they select: `popGemeinde(year = 2021)` returns `jahr_n`.
- Attributes and list components of the same functions are not data
  columns and follow the general rule (`attr(x, "repairedGemId")`,
  `sourceInfo(x)$retrievedAt`).
- Code values in such columns that the package defines itself are
  kebab-case (§3.1.1): `mutation_type_c = "rename-reassign"`. Codes taken
  over from the source keep its spelling (`"GDETYP2020_9"`, `"ZH"`).

*Status: adopted 2026-10-16.*



### Design Rule: Missing-value handling (`NA` policy)

Missing data are not a calling error. Returning `NA` lets a computation over
many variables or groups run to the end; an error aborts all of it. Removing
missing values by default is avoided as well, because it silently changes
the sample actually used.

| Situation | Behaviour |
|---|---|
| missing values, `na.rm = FALSE` (default) | return `NA` |
| missing values, `na.rm = TRUE` | remove them, then compute |
| nothing left to compute on (empty input, or empty after removal) | return `NA`, **no** warning |
| invalid argument (`probs = 1.5`, negative weight, unknown type, bad `conf.level`) | error |

This is the behaviour of `mean()`. It is binding for the suite even where a
base-R function does otherwise — `stats::quantile()` and `IQR()` stop on
`NA`; `quantileX()` and `iqrX()` return `NA`. A consistent rule across the
suite outweighs mirroring the individual base-R functions.

**Details, all binding:**

1. **`NaN` is treated like `NA`**, in the data and in weights. `is.na()` and
   `anyNA()` cover both, so no separate test is needed.
2. **Weights.** An observation is missing if its value *or* its weight is
   missing; `na.rm = TRUE` drops the pair. A missing weight is missing data;
   an infinite or negative weight is an invalid argument and an error.
3. **Arguments are validated before any early `NA` return.** Missing data
   must never mask an invalid call: `quantileX(c(1, NA), probs = 1.5)` is an
   error, not `NA`.
4. **Result structure is preserved.** The `NA` result has the shape of a
   regular one: a scalar stays `NA_real_` (double, not logical), a named
   vector keeps its length and names — `c(est = NA, lci = NA, uci = NA)`
   for an interval, one named `NA` per `probs` for quantiles.
5. **No warning for missing values** or for data that are empty after their
   removal. A warning is reserved for a problem the caller probably did not
   intend — e.g. observations left over but all with weight zero, which is
   an unusable weighting scheme, not missing data.
6. **`NA` inside a vector-valued argument affects its own position only.**
   `quantileX(x, probs = c(0.25, NA, 0.75))` returns `NA` in the middle and
   regular quantiles at both ends, as `stats::quantile()` does. A value
   outside the admissible range is still an error (3).
7. **Independent samples are cleaned separately.** For `x`/`y` of a
   two-sample statistic, `na.rm = TRUE` removes the missing values of each
   sample on its own. `complete.cases(x, y)` treats them as pairs: with
   unequal lengths it stops, with equal lengths an `NA` in `x` silently
   discards the valid `y` at the same position. `complete.cases()` is only
   correct for **paired** data (rows of a matrix, `weights`, paired tests).
8. **All-`NA` logical input.** `c(NA, NA)` is *logical*. A type check that
   runs before the `NA` handling rejects the natural way of writing "all
   missing"; convert first:
   `if (is.logical(x) && all(is.na(x))) x <- as.numeric(x)`.
   (Same class of defect as `applySides()` and `relRisk`, §8.1.3.)

#### Examples

```r
mean(c(1, NA))                   # NA
mean(c(1, NA), na.rm = TRUE)     # 1

quantileX(c(1, NA, 3))                            # named NA per prob
quantileX(c(1, NA, 3), probs = 1.5)               # error (rule 3)
quantileX(1:4, probs = c(0.25, NA, 0.75))         # NA only in the middle
quantileX(c(NA, NA), weights = c(1, 1), na.rm = TRUE)   # NA, silently
quantileX(1:3, weights = c(0, 0, 0))              # NA with warning
```

#### Recommended implementation pattern

Order: validate arguments → handle missing values → handle empty data →
compute.

```r
f <- function(x, weights = NULL, conf.level = NA, na.rm = FALSE, ...) {

  # 1. arguments -- everything, before any early return
  if (is.logical(x) && all(is.na(x))) x <- as.numeric(x)
  if (!is.numeric(x)) stop("'x' must be numeric")
  withCI <- !(length(conf.level) == 1L && is.na(conf.level))
  if (withCI) checkConfLevel(conf.level)
  ...

  naResult <- if (withCI) c(est = NA_real_, lci = NA_real_, uci = NA_real_)
              else NA_real_

  # 2. missing values (NaN included); a pair is missing if either part is
  miss <- is.na(x)
  if (!is.null(weights)) miss <- miss | is.na(weights)
  if (any(miss)) {
    if (!na.rm) return(naResult)
    x <- x[!miss]
    if (!is.null(weights)) weights <- weights[!miss]
  }

  # 3. nothing left: empty data, not an error, no warning
  if (length(x) == 0L) return(naResult)

  # 4. compute
  ...
}
```

Two independent samples:

```r
if (na.rm) {
  x <- x[!is.na(x)]
  if (!is.null(y)) y <- y[!is.na(y)]
} else if (anyNA(x) || anyNA(y)) {
  return(naResult)
}
```

Multivariate (paired) input:

```r
if (na.rm) {
  data <- data[complete.cases(data), , drop = FALSE]
} else if (anyNA(data)) {
  return(naResult)
}
```

Reference implementations: `quantileX()`, `iqrX()`, `hodgesLehmann()`.

*Status: adopted 2026-09-28. Supersedes the earlier version of this rule,
which made an empty sample after removal an error.*

#### Scope: tests

The policy above is written for estimators. A test is different: it
answers one question about the data at hand, and a result of `NA` answers
none. Decided 2026-10-04 and 2026-10-05:

1. **The default method removes incomplete cases**, as `kruskal.test()`
   and `t.test()` do, and says so in `@details`. Group comparisons do it
   through `bedrock::resolveGroups()`, so that value and group are dropped
   together. A test that has an `na.rm` argument defaults it to `TRUE`
   (`runsTest()`).
2. **The formula method of a group comparison uses `na.action = na.pass`**
   and leaves the missing values to the default method, so that they are
   handled in one place (`dunnTest`, `conoverTest`, `nemenyiTest`, ...).
3. **A formula that describes a model keeps the `na.action` of `lm()`**:
   `durbinWatsonTest(formula, ...)` and `scheffeTest(formula, ...)` fit a
   model first, and the model frame is where its missing values belong.

An estimator that returns a structured object follows the policy for
estimators, point 4: `confusion(x, ref)` with missing values and
`na.rm = FALSE` returns the table of the complete pairs and `NA` for every
statistic.

*Open:* `impute()` defaults to `na.rm = TRUE`, because the replacement
value is computed from the observed values. Either an explicit exception
or another name for the argument.


### Grouping argument by function family

The grouping argument name follows the base-R function being extended:

| Context | Argument name |
|---------|--------------|
| Extensions of `kruskal.test`, `oneway.test` | `g` |
| Extensions of `t.test`, `wilcox.test` | `x`, `y` |
| All other contexts (desc, plot, reshape, utility) | `groups` |

Examples: `jonckheereTerpstraTest`, `leveneTest`, `dunnTest` → `g`;
`siegelTukeyTest`, `mosesTest`, `yuenTTest` → `x`, `y`;
`toWide`, `plotDot`, `plotBox`, `resolveGroups` → `groups`.

`cochranQTest` and `pageTest` extend `friedman.test` and take its `y`,
`groups`, `blocks`.



## 3.5 Method Strings (User Interface)

External options:

- lowercase
- hyphen-separated, kebab-case
- no spaces
- no cryptic abbreviations
- terminology close to the literature

```text
"wald"            "wald-cc"        "wilson"
"wilson-cc"       "wilson-mod"     "jeffreys"
"clopper-pearson" "agresti-coull"  "mid-p"
```

Two exceptions: `"two.sided"` is fixed by the `sides` contract (§4.1) and by
`alternative` in base R; and enum values forwarded to a third-party
function keep its spelling (§3.4).

Internal naming:

- underscore `_`
- private functions with `.` prefix

```text
.binomCI.wilson_mod
.binomCI.clopper_pearson
```

### What `method` may and may not mean

In estimators and CI functions (every function that carries a `conf.level`
today or could carry one) `method` means **the interval method** and
nothing else. It selects how the confidence interval is computed, never
which quantity is estimated.

Outside that scope the reservation does not apply: tests, utilities, plot
functions and conversions use `method` and `type` freely, as §4.3 lists
them, and look-alikes of base-R functions keep the base meaning
(`corTest(method = "pearson")`).

An argument that selects the estimator gets its own name:

| Selects | Name | Example |
|---|---|---|
| the interval method | `method` | `gmean`, `cramerV`, `medianCI` |
| among estimators of the same quantity | `estimator` | `skew`, `kurt` |
| the difference function, i.e. another quantity | `metric` | `krippAlpha` |
| the bootstrap interval type, through `...` | `type` | `contCoef`, `bootCI` |

Within the same scope, `type` is reserved for the bootstrap interval type (`"perc"`, `"bca"`, ...)
that travels through `\dots` and is validated by `.extractBootArgs()`. A
formal named `type` shadows it and must not be introduced for anything
else — `krippAlpha` briefly carried one for the measurement level, which
made `type = "perc"` a `match.arg()` error about nominal and ordinal. `icc` still
carries one for agreement/consistency and is to be changed to `definition`.
A `type` inherited from base R in a function without bootstrap dots
(`quantileX(type = 7)`) is unaffected.

`level` is unavailable where `levels` already holds category values.

### `match.arg()` placement

Every enum formal is matched **at the top of the function**, before any
branching:

```r
# correct
direction <- match.arg(direction)
sides     <- match.arg(sides)
method    <- match.arg(method)

# incorrect — a misspelled value is caught only in the branch that uses it,
# so it passes unnoticed whenever that branch is not taken
switch(match.arg(direction), row = ..., column = ...)
```

This is not hypothetical: `gkTau` matched `direction` inside `switch()`,
and `gkLambda` matched `sides` inside the interval branch, where
`conf.level = NA` skipped it entirely. `gkLambda` also carried a `method`
formal that was never matched at all.

The check is one pass over the namespace — see §8.1.6.


## 3.6 Namespace Usage for Base-R Functions

Functions from the standard attached packages (`base`, `stats`, `graphics`, `grDevices`, `utils`, `methods`) are called **without** explicit namespace qualification:

```r
# correct
plot(...)
lines(...)
density(...)

# incorrect
graphics::plot(...)
stats::density(...)
```

Explicit qualification (`pkg::fun`) is used only for functions from non-base packages or in case of name conflicts.

### 3.6a Base-Distributed but Non-Attached Packages (`tools`, `parallel`, `compiler`, ...)

Packages like `tools` ship with R but are **not** on the default search path — unlike `base`/`stats`/`utils`/etc., calling one of their functions unprefixed requires an explicit `@importFrom` somewhere in the package, or it fails at runtime with "could not find function".

Because a single `@importFrom` makes the symbol available **package-wide** (not just in the file that declares it), it is easy to add a second unprefixed call site elsewhere without noticing the dependency already exists — or without adding it if it doesn't. This has caused real runtime bugs (e.g. `tools::Rd_db` called unprefixed with no `@importFrom` anywhere in the package).

**Rule:** before calling such a function unprefixed, `grep` the package for an existing `@importFrom pkg fun`. If none exists, add one at your own call site. A redundant `@importFrom` for the same symbol in two files is harmless; a missing one is a shipped bug.

```r
# correct
#' @importFrom tools Rd_db
...
rd_db <- Rd_db(package)

# incorrect — no @importFrom anywhere in the package
rd_db <- Rd_db(package)
```

## 3.7 C++ Functions

C++ functions use snake_case with a `_cpp` suffix and are registered via:

```cpp
// [[Rcpp::export]]
```

They are not exported in the NAMESPACE and therefore are not accessible to users via `::`.

The `_cpp` suffix conventionally marks them as internal implementation details.

Examples:

```text
kurt_cpp
kurt_weighted_cpp
conDisPairsTab_cpp
```

### 3.7a Precision Boundary for Wide-Integer C++ Functions

R has no native integer type wider than 32-bit; values are passed to `.Call()` as `double`. A C++ function operating on `uint64_t`/`int64_t` can validate its input up to that type's own range (e.g. `x < 2^63`), but this is **not** the effective input boundary as seen from R: a `double` can only represent integers **exactly** up to `2^53` (`.Machine$double.xmax` is not the relevant limit here — mantissa precision is). Above `2^53`, the value may already have been silently rounded by R *before* it reaches the C++ function, so a technically-successful C++ computation can silently factor, hash, or index the wrong number.

**Rule:** the R-level wrapper around such a function must validate against `2^53`, not against the C++ type's nominal range, and the C++-side range check exists only as defense in depth. Document the `2^53` boundary in `@details`/`@param`, and where a genuine need for larger values exists, point to a package offering arbitrary-precision integers (e.g. `gmp`) rather than widening the C++ type further.

```r
# the R wrapper must enforce this, even though the C++ signature
# and its internal check nominally allow up to 2^63
if (any(n > 2^53))
  stop("'n' must not exceed 2^53; R doubles cannot represent larger ",
       "integers exactly.")
```

---

# 4. Argument Order in Functions

## 4.1 Statistical Functions

Exported statistical functions follow this order:

1. **Data** — `x`, `y`, `n`, possibly matrix or formula inputs
2. **Inference / CI control** — `conf.level`, `sides`, `method`
3. **Estimator definition** — `estimator`, `metric`, `model`, `unit`,
   `weights`, `correct`, tuning constants
4. **Data handling** — `na.rm`, `subset`, `output`
5. **`...`**

Core principle: the inference block sits at the **same position in every
function**. Someone looking for `sides` finds it directly after the data,
whatever the statistic. That is a property of the reader, not of the
mathematics, and it is what makes the rule worth having — the earlier
justification ("CI construction depends on the estimator") describes a real
dependency but says nothing about where an argument should be typed.

The rule is checkable in one line, because everything before `conf.level`
must be a data argument and nothing else:

```r
a  <- names(formals(f))
i  <- match("conf.level", a)
ok <- all(a[seq_len(i - 1L)] %in% dataArgs)
```

Example `skew`:

```r
skew(
  x,
  # Inference
  conf.level = NA,
  sides      = c("two.sided", "left", "right"),
  method     = c("boot", "classic"),
  # Estimator
  estimator = 3,
  weights   = NULL,
  # Data handling
  na.rm = FALSE,
  ...
)
```

### Which of the three inference arguments must be present

- `conf.level` — in every function that can produce an interval.
- `sides` — likewise. Wherever an interval exists, both of its ends can be
  asked for separately.
- `method` — **only once there are at least two methods.** A formal with a
  single legal value cannot change the result; it is a label, and labels
  belong in the documentation. The asymmetry decides it: adding a formal
  later is backward compatible, removing one is not. So `method` appears
  when the second method does, not in anticipation of it.

Consequently the rule fixes the **order** of the inference arguments, not
that all three are present.

### `conf.level` default

- Functions that return a CI together with the result, e.g. `skew`, `icc`:
  `conf.level = NA`, no CI by default
- Dedicated CI functions, e.g. `meanCI`, `binomCI`: `conf.level = 0.95`

Both return an **unnamed scalar** when `conf.level = NA`, and a named
`est`/`lci`/`uci` vector otherwise (§5.6).

### `sides` semantics

`sides` names the side on which the **finite** bound lies:

| Value | Finite bound | Open side |
|---|---|---|
| `"two.sided"` | both | — |
| `"left"` | `lci` | `uci` |
| `"right"` | `uci` | `lci` |

The open side is reported at the **boundary of the parameter space**. Most
statistics in the suite are bounded, so this is the ordinary case rather
than an exception: a correlation opens to ±1, an association measure in
[0, 1] to 0 or 1, Pearson's *C* to `sqrt((m-1)/m)`. Where the parameter
really is unbounded, ±`Inf` is used — a relative risk opens upwards to
`Inf` but downwards only to 0, a location estimator to both infinities,
Cronbach's alpha to `-Inf` and 1. An interval never claims a value the
statistic cannot take.

The implementation is `applySides()`, never hand-written — see §8.1.4.

### One-sided level

A one-sided bound at level γ is the corresponding end of the two-sided
interval at level 2γ − 1: a 95 % lower bound is the lower end of the
two-sided 90 % interval. Two consequences, both binding:

- The adjusted level goes into the machinery; `conf.level` itself stays
  untouched, because the branches around it test for `NA`.
- A one-sided interval requires `conf.level > 0.5` and is **refused** below
  it, where the adjusted level would not be positive. Every function uses
  the same message:

```r
if (sides != "two.sided" && !is.na(conf.level) && conf.level <= 0.5)
  stop(gettextf(
    "a one-sided interval needs 'conf.level' above 0.5, not %g",
    conf.level), domain = NA)
```

Without the guard the normal quantile turns negative and the two bounds
come back in reverse order — and an elementwise clamp does not notice.

### Relationship to DescTools

The semantics are those of DescTools: there, too, `sides = "left"` gives a
finite `lci` and `uci = Inf`. Code carried over behaves identically; there
is no breaking change and no NEWS entry.

Against `alternative` in tests the correspondence is crossed, because the
two arguments name different things — `alternative` the direction of the
hypothesis, `sides` the bounded end of the interval:

| `sides` | `alternative` in `t.test()` |
|---|---|
| `"two.sided"` | `"two.sided"` |
| `"left"` | `"greater"` |
| `"right"` | `"less"` |

*Corrected 2026-10-22. An earlier version of this section stated that the
convention was the reverse of DescTools and called for a breaking-change
entry; both were wrong.*

### Open: estimator arguments that name the target

An estimator argument that determines *what* is estimated rather than *how*
is a candidate for standing before `conf.level`, because an interval
without a target is meaningless. The pressing case is
`quantileCI(x, conf.level, ..., probs)`: both arguments are probabilities in
(0, 1) and both are plausibly 0.95, so `quantileCI(x, 0.9)` reads as "the
90th percentile" and means "confidence level 90 %" — and it does not fail,
it computes something else.

`ordAssocs(which)` and `meanCI(trim)` are the same shape but harmless:
`ordAssocs` is normally reached through its wrappers, and `trim` has no
plausible 0.95 value.

*Undecided. Until then `quantileCI` keeps `probs` where it is.*

### Tests keep `alternative`

Decided 2026-10-04. Tests are look-alikes of `t.test()` and keep its
signature: `alternative` instead of `sides`, `conf.level` after the test
arguments. `sides` names the side with the finite bound, `alternative` the
direction of the hypothesis, and the two are crossed (`"left"` ↔
`"greater"`, see above). On a test, where readers expect `alternative`,
`sides = "left"` would read as the opposite of what it does.

Applies to `signTest`, `tTestSummary`, `zTest`, `yuenTTest` and
`brunnerMunzelTest`. Post-hoc tests follow `TukeyHSD(conf.level)` and
carry `conf.level` without `sides`: `dunnettTest`, `gamesHowellTest`,
`scheffeTest`, `postHocTest`. All of them are on the exception list of
`auditCI()` (§8.1.6).

`corCI` is not among them: it takes `sides` like every other CI function.


## 4.2 Plot Functions

Plot functions follow this order:


```text
DATA
LABELS
AXES
STATISTICS
STRUCTURE
STYLE
FEATURES
FRAMEWORK
...
```

| Group | Typical arguments |
|---|---|
| DATA | `x`, possibly `y`; `fit` for model diagnostics (§3.3 H) |
| LABELS | `main`, `xlab`, `ylab` |
| AXES | `xlim`, `ylim` |
| STATISTICS | `nBins`, `conf.level`, `method`, `metric`, `threshold` |
| STRUCTURE | `cluster`, `order`, `groups`, `gap`, `items` |
| STYLE | `col`, `lwd`, `pch`, `cex`, `bg`, `border`, `grid`, `box` |
| FEATURES | `legend`, `text`, `labels`, `smooth`, `rug` |
| FRAMEWORK | `stamp` |

All formals stand before `...` (§4.4).

STATISTICS-Argumente bestimmen, **was gerechnet wird**, bevor irgendetwas
gezeichnet wird. Sie stehen vor STRUCTURE, weil ein Plot ohne die Rechnung
keine Struktur hat, die man ordnen könnte. Innerhalb der Gruppe gilt eine
eigene Reihenfolge, nicht die von §4.1: erst was die Grösse definiert
(`nBins`, `metric`), dann die Inferenz (`conf.level`, `method`). In einem
Plot ist das Intervall Beiwerk zur gezeichneten Grösse; in einem Schätzer
ist es der Block, den man an fester Stelle sucht.

Die Regel aus §4.1, dass `method` erst mit dem zweiten Verfahren
erscheint, gilt hier unverändert. `plotBinnedResid()` hat zwei Bandtypen
und trägt deshalb `method = c("model", "empirical")`; `plotCalibration()`
hat einen und trägt keins.



## 4.3 General Utility Functions

General utility functions (vector operations, string functions, data
manipulation) follow this order:

1. **Primary input** — `x`, `y`, `data`, `formula`, `fit`
2. **Secondary input** — `breaks`, `groups`, `weights`, `subset`
3. **Method control** — `method`, `type`, `output`
4. **Numeric tuning** — `R`, `maxIter`, `threshold`
5. **Data handling** — `na.rm`
6. **`...`**

Core principle: input before control, control before tuning.

Example `closest`:

```r
closest(
  x,
  val,
  # Method
  output = "value",
  # Data handling
  na.rm = FALSE
)
```

`output` takes `"value"` or `"index"`. It is recycled along `val` and
matched with `several.ok = TRUE`, which is why its default is the single
value and not the enumeration of §5.1: the full vector as a default would
ask for both.

## 4.4 Position of `...`

In plot functions every formal stands **before** `...`; the dots come last
and carry the generic graphics parameters (§6.1).

```r
plotProbDist(
  breaks, FUN,
  # Labels
  main  = NULL,
  ylab  = "density",
  # Axes
  xlim  = NULL,
  # Style
  col     = NULL,
  density = 7,
  grid    = .useTheme,
  box     = .useTheme,
  # Features
  areaLabels  = NULL,
  breakLabels = NULL,
  # Framework
  stamp = .useTheme,
  ...
)
```

Decided 2026-10-04, replacing the earlier rule that toggle arguments go
after the dots. That rule bought exact matching for toggles, but no plot
function implemented it, five functions had drifted to placing *all*
formals after the dots, and a mistyped toggle name then disappears into
the dots without a message. One layout for all plot signatures is worth
more than exact matching for a few arguments; partial matches are caught
by `options(warnPartialMatchArgs = TRUE)` in the tests (§3.3 I).

**Exception: dots that carry data.** Where the dots take further samples,
as in `boxplot(x, ...)`, they follow the first argument:

```r
plotViolin.default(
  x, ...,
  # Labels
  main = NULL, xlab = "", ylab = "",
  # Axes, Statistics, Structure, Style, Features as in §4.2
  # Framework
  stamp = .useTheme
)
```

This holds for the default methods of `plotDens()`, `plotRidge()` and
`plotViolin()`. Their other formals follow in the order of §4.2 and are
matched by full name only. The formula methods have no such dots and
follow the general rule.

---

# 5. Programming

## 5.1 Default Handling

- All valid options appear in the `formals()` default
- First entry = default
- No hardcoded default strings in the body
- No duplicate source of truth

Exception: an argument whose default is inherited, from an option or from
the object being printed, has the default `NULL` (§10.3).

## 5.2 Method Resolver

DescToolsX uses `.resolveMethod()` instead of `match.arg()` where extended resolution is needed, such as alias mapping, multiple selections, or hidden options.

`match.arg()` remains allowed for simple cases.

`.resolveMethod()` must:

- support partial matching
- support alias mapping
- be deterministic, with no guessing in ambiguous cases

Pattern with `.resolveMethod()`:

```r
if (missing(method)) {
  method <- formals(sys.function())$method[[1]]
} else {
  method <- .resolveMethod(method, several.ok = TRUE)
}
```

## 5.3 Defensive Programming

Exported functions must:

- perform type checks
- perform length checks
- validate scalar returns
- avoid silent NA cascades
- explicitly document boundary handling

## 5.4 Error Messages

- Clear and concrete
- No humor
- No internal terminology
- Always include argument names

Example:

```text
"Argument 'x' must be numeric and non-empty."
```

## 5.5 Backward Compatibility

- Old method names are accepted as aliases
- Internally, they are immediately mapped to canonical names
- No breaking changes without an alias layer

**Scope: from the first CRAN release of a package on.** Before it, renames
are made hard, without an alias layer (decided 2026-10-04): an alias of a
name nobody outside the maintainer has used only lengthens the API that
then has to be carried. NEWS still lists every such change as breaking.
After the release, argument values get aliases mapped to the canonical
value; renamed output columns get a documented transition instead,
because a second column would change the data contract itself.


## 5.6 Confidence Interval Output Convention

All CI functions use the following element names:

- `est` (point estimate)
- `lci` (lower confidence interval bound)
- `uci` (upper confidence interval bound)

This convention is binding and must not be changed without a major version
bump.

With `conf.level = NA` the return value is the point estimate as an
**unnamed scalar**, not a one-element named vector.

**Read a returned interval by name, never by position.** A helper that
returns a shorter or differently ordered vector must fail loudly rather
than have its bounds shifted or relabelled:

```r
# correct
if (!all(c("est", "lci", "uci") %in% names(ci)))
  stop("<callee>() did not return the expected 'est'/'lci'/'uci' vector.")
lci <- ci[["lci"]]

# incorrect — relabels whatever comes back
names(ci) <- c("est", "lci", "uci")
```

The incorrect form was live in `krippAlpha()`; `.relRiskUseOr()` and
`.pearsonCI()` carry the check.


## 5.7 Pipe Operator Usage

The native pipe (`|>`) is reserved for `@examples` and vignettes, where
readability of a step-by-step chain matters more than anything else —
it should read in the same left-to-right direction as the chain is
described in prose (see `color-conversion-overview.R` for the pattern).

Function bodies (internal implementation) do not use `|>`. Nested calls
or intermediate variables remain the standard there, for consistency
with the existing codebase and to keep stack traces/debugging
straightforward.

```r
# @examples — use the pipe
c(0.2, 0.6, 0.9) |> cmyToCmyk() |> cmykToRgb()

# function body — no pipe
cmykToRgb <- function(col, maxColorValue = 1) {
  cmyk <- cmyToCmyk(col)
  cbind(...)
}
```

---



## 6.1 Graphical Parameters in Plot Functions

Graphical parameters are passed via `...` and applied through `.applyParFromDots()`.

Plot functions do not manually process graphical parameters from `...`.

Which arguments are explicit and which are passed via `...` is **context-dependent**:

- the 2–3 most important visual parameters for the given function are explicit, so users see them in quick tips
- less central parameters such as `cex`, `cex.axis`, `las`, `mar`, `oma` go through `...`

Example `plotDot`:

- explicit: `col`, `pch`
- through `...`: `cex`, `las`

**Explicit vs. implicit graphical parameters**

- Key parameters of the respective function may be explicit
- Generic base parameters always go through `...`

Example:

```text
plotDot():
- explicit: col, pch
- through ...: cex, lwd, las
```

## cex policy

`cex` means symbol size. Text is sized through the specific parameters.

- Functions that draw symbols (`plotXY`, `plotDot`, `plotQQ`, ...) declare
  `cex = .useTheme` as a documented STYLE formal next to `col`, `pch` and
  `bg`, resolve it against the theme, and pass it explicitly to
  `points()`. `plotXY.default` is the reference.
- All other plot functions do not know `cex`. It is never routed to `par()`
  (`.applyParFromDots()` excludes it by default): setting `par(cex=)` scales
  the text line height and thereby the margins (`mai = mar * line height`),
  silently changing the plot layout.
- Fine-grained text sizing in plot functions uses the specific parameters
  (`cex.axis`, `cex.lab`, `cex.main`), which pass through the dots to
  `par()` without side effects.
- Annotation helpers whose only job is to draw text onto an existing plot
  (`barText`, `boxedText`, `colLegend`, `stamp`, `textLegend`, `abcCoords`,
  `spreadOut`) may declare `cex` as the size of that text. There is no
  symbol it could be confused with.
- Global scaling (e.g. presentation mode) is a theme concern, declared once
  via options and resolved in `.theme()`, never per call site via `cex`.


## 6.2 Bootstrap Arguments

Where the bootstrap is one of several interval methods, its arguments
(`type`, `R`, `parallel`, etc.) go through `...` and are internally
extracted via `.extractBootArgs()`. `method` is not among them: it is the
formal that selects the bootstrap in the first place (§3.5). This
function is available internally in several packages in the file
utils-ecosys:

```r
dots      <- list(...)
boot_args <- .extractBootArgs(dots)

boot::boot(..., R = boot_args$R, parallel = boot_args$parallel)
```

Forbidden:

- direct use of `getDotsArg()`
- direct access to `...` in the function body
- argument parsing inside `apply` / `replicate`

**Dots shared with a user function.** In `bootCI(x, FUN, ...)` the dots
also carry the arguments of `FUN`. The bootstrap arguments (`type`,
`parallel`, `ncpus`) are split off by name first and only the rest is
passed on. A `FUN` with an argument of the same name is wrapped by the
caller: `bootCI(x, function(z) quantile(z, 0.9, type = 7))`.

**`R` as a formal.** Where resampling is the only way the function can
compute its result, `R` is a formal, because the function cannot run
without it: `bootCI`, `coefCI`, `rSq`, and permutation or Monte Carlo tests
(`jonckheereTerpstraTest`, `hoeffdingD`, `jarqueBeraTest`). The number of
resamples is always called `R` (§13.6), never `nPerm` or `nresample`.

**No `seed` argument**, in either case; see §8.3.

## 6.3 Flexible Argument Pattern for Graphical Elements

Arguments such as `xax`, `yax`, `grid`, and `legend` follow a unified flexible pattern:

| Value | Meaning |
|---|---|
| `TRUE` | Draw element with package defaults |
| `FALSE` / `NA` | Suppress element |
| `NULL` / `.useTheme` | Use package option / theme (§9.3) |
| `list(...)` | Draw element with custom parameters |

`NA` means "nothing", as it does for `main` (§9.4) and `stamp` (§9.5),
where the inner leg of a delegation passes `stamp = NA` to suppress its
own stamp. An earlier version of this table read `NA` as "use package
option", which contradicted both.

**Elements with a selection.** Where an element is drawn in categories or
parts (`addGewaesser(lakes = , rivers = )`), the same values apply, and a
vector selects:

| Value | Meaning |
|---|---|
| `TRUE` | Draw the default selection |
| `FALSE` / `NA` | Draw nothing |
| a vector | Draw exactly these categories |

The default is written into the signature as `TRUE` or `FALSE`, not
hidden behind `NULL`, so the reader sees what is drawn:

```r
addGewaesser(lakes = TRUE, rivers = FALSE, ...)
```

The test for "nothing" is `bedrock::isNone()`, not a local copy:

```r
isNone <- function(x) isFALSE(x) || (length(x) == 1L && is.atomic(x) && is.na(x))
```

*Decided 2026-12-11.*

Implementation via `.callIf()`:

```r
.callIf(graphics::grid, grid, defaults = th$grid)
```

For `grid` and `box` specifically, use the dedicated dispatchers
`.drawGrid()`/`.drawBox()` (see 9.2) rather than calling `.callIf()`
directly - they wrap the same pattern and additionally understand the
`.useTheme` sentinel (9.3), which raw `.callIf()` does not.

DescToolsX does **not** use legacy base-graphics string flags such as `xaxt = "n"`.

Instead:

```r
yax = FALSE
```

---

# 7. Color Conventions

## 7.1 Argument Name

Always use `col`, never `cols` — also for palettes or multiple colors:

```r
col = "red"
col = c("red", "blue", "green")
col = colorRampPalette(...)(20)
```

## 7.2 Related Color Arguments

If different graphical elements require different colors, follow base R:

```r
col     # main color
border  # border color for polygons/boxes
bg      # symbol fill color
```

---

# 8. Statistical Functions

## 8.1 CI Functions

### 8.1.1 Default confidence level

Dedicated CI functions (`meanCI`, `binomCI`, etc.) use `conf.level = 0.95` as default.

Functions that optionally include a CI use `conf.level = NA`.

### 8.1.2 Where the interval lives

An interval either lives inside the estimator (`conf.level = NA` in its
signature) or in a dedicated sibling named `<estimator>CI`. Which of the two
applies is not a matter of taste or of how long the estimator has grown:

> **Split** the interval into a `<estimator>CI()` function when the estimator
> admits inputs or options for which no interval is defined or implemented.
> **Keep it inline** when every admissible call has one.

Worked through the existing suite:

| Estimator | admissible calls without an interval | Placement |
|---|---|---|
| `coefVar()` | `lm` / `aov` methods | `coefVarCI()` |
| `varX()` | `Freq` method, weighted input | `varCI()` |
| `meanX()` | `trim > 0` (Winsorized variance not implemented) | `meanCI()` |
| `skew()`, `kurt()` | none — the bootstrap carries every combination | inline |
| `tukeyBiweight()` | none | inline |
| `uncertCoef()`, `yuleQ()` | none | inline |

Rationale: an inline `conf.level` that works for some argument combinations
and not for others is the "documented argument without effect" failure at the
level of the API rather than of a single branch. The number of arguments an
estimator carries is *not* the criterion — `skew()` and `tukeyBiweight()` both
carry `method`, `R` and further bootstrap arguments and are still correctly
inline, because there is no way to call them that leaves the interval
undefined.

Three consequences that come with a split:

- The estimator must **not** silently accept `conf.level`. Otherwise the caller
  has to guess which of the two designs a given function follows.
- The `<estimator>CI()` function **calls** the estimator instead of
  reimplementing it, and passes on every argument that changes the estimate
  (`weights`, `unbiased`, ...). Recomputing the point estimate separately is
  how `coefVarCI()` once ended up centring its interval on the plain,
  unweighted CV.
- Both directions carry an `@seealso` to the other. With a rule that depends on
  whether a theory exists rather than on the function name, discoverability is
  the only thing the user has to go on.

*Status: adopted 2026-08, to be re-examined against practice — the criterion is
new, the placements in the table above are the existing state it was derived
from.*


### 8.1.3 Shared argument checks

`conf.level` and logical flags are validated by the exported bedrock
helpers, not per function:

```r
conf.level <- checkConfLevel(conf.level)
checkFlag(correct)
```

`NA` means "no interval wanted" and is accepted. A function whose result
always carries the interval — the tests, `blandAltmanData()`,
`conf.table()` — calls `checkConfLevel(conf.level, allowNA = FALSE)`
instead, so that the refusal comes from the same place and in the same
words.

Both live in `bedrock/R/checks.R` and are imported via
`@importFrom bedrock checkConfLevel checkFlag`. They are in bedrock and not
in each package because a copy per package is exactly how the suite ended
up with three wordings for one condition — "must be a single value", "a
single number in (0, 1)", "must lie in (0, 1)" — which then broke tests
that matched on the message text.

The order of the tests inside `checkConfLevel()` is the point of the
helper. `NA` is *logical*, so a check that leads with `!is.numeric()`
rejects the default most of these functions carry; and `is.na()` on a
vector of length other than one turns the surrounding `if` into the error
message, which then talks about the condition instead of the argument.
Length first, then type, then range, with `NaN` excluded explicitly. All
four failure modes were live in the suite: `relRisk` refused its own
default, `contCoef`, `cramerV`, `gkLambda` and `.yuleCoef` aborted inside
`if (is.na(conf.level))`.

**Tests assert on the argument name, not on the message text:**

```r
# correct — survives a rewording of the shared message
expect_error(f(conf.level = NULL), "conf.level")

# incorrect
expect_error(f(conf.level = NULL), "must be a single value")
```

The message wording is now a suite-wide contract; the argument name is the
part a caller can rely on.

`checkFlag(x, name = deparse(substitute(x)))` takes the name from the
expression passed, so `checkFlag(correct)` reports `'correct'` by itself
and name and message cannot drift apart. `checkConfLevel()` deliberately
has **no** name argument: a second name invites back the variety the helper
removed.

### 8.1.4 Applying `sides`

`applySides(ci, sides, lo, hi)` clamps both bounds to the parameter range
and opens the side that `sides` leaves open. It is the only implementation;
hand-written variants produced four different defects across the suite —
inverted in two functions, ignored after the level adjustment in a third,
`NA` where a boundary belonged in a fourth.

```r
c(est = v, applySides(ci, sides, lo = 0, hi = 1))
```

`NA` bounds survive it, because the ordering check is guarded with
`!anyNA(ci)`.

Parameter ranges as adopted:

| Range | Statistics |
|---|---|
| −1 … 1 | `ccc`, `cohenKappa`, `pabak`, `kappaM`, `krippAlpha`, `icc`, `pearsonCor`, `spearmanCor`, `yuleQ`, `yuleY`, gamma, tau-a/b/c, Somers' *D* |
| 0 … 1 | `cramerV`, `gkLambda`, `gkTau`, `uncertCoef`, `gini`, `percAgreement`, c statistic |
| 0 … `sqrt((m-1)/m)` | `contCoef`, or 0 … 1 with Sakoda's correction |
| 0 … `Inf` | `relRisk`, `oddsRatio`, `gmean`, `hmean`, `coefVarCI` |
| −`Inf` … 1 | `cronbachAlpha` |
| −`Inf` … `Inf` | `huberM`, `tukeyBiweight`, `hodgesLehmann`, `cohenD`, `glassDelta`, `skew` |
| −π … π | `cohenH` |

Where a function reports several measures with different ranges, the range
is looked up per measure and a measure without a recorded range is an
error, not an inheritance of somebody else's bounds — see
`.ordAssocRange` / `.ordAssocApplySides()`.

Where the range depends on an argument, it is derived before the call:
`contCoef` from `correct` and `min(dim)`, `brierScore` from `scaled`
(0 … 1 unscaled, −`Inf` … 1 scaled), `kurt` from `estimator` (excess
kurtosis is bounded below by −2, raw kurtosis by 1), `icc` from
`model`/`type`.

### 8.1.5 Where the interval is undefined

An interval that cannot be computed is reported as `NA` bounds with a
warning that names the reason. The point estimate is still returned.

```r
warning("the z-transformation needs more than 3 observations; ",
        "no interval computed", call. = FALSE)
```

Not as a degenerate interval at the estimate, and not as the whole range.
Both were live and both are worse than `NA`:

- `(rho, rho)` at |rho| = 1 — the Fisher transformation is infinite there,
  and the collapsed interval rules out every value below 1, which no finite
  sample supports.
- `(0, 1)` or `(-1, 1)` for *n* ≤ 3 — looks like a computed result and is
  merely the parameter range. Worse, it was inconsistent with its own
  neighbour: at *n* = 3 the Fisher half-width is infinite and gave the full
  range, at *n* = 2 `sqrt()` gave `NaN` plus a bare "NaNs produced".

`cramerV` (`.fisherHalfWidth()`) and `spearmanCor` follow this.

### 8.1.6 Machine checks

Three audits, each catching a class the review found repeatedly. They
belong in the test suite, not in a one-off script.

- **`auditCI()`** — for every exported function with a `conf.level`
  formal: is `sides` present, is `checkConfLevel` reached, is
  `applySides` reached, is the argument order right? It follows the
  **call graph transitively**, because a wrapper that delegates to a
  parent (`gkGamma` → `ordAssocs`) is correct without having either name
  in its own body. Exception list, each entry with its reason: tests that keep
  `alternative` and post-hoc tests without `sides` (§4.1); bands and
  reference regions (§8.1.8); and three functions whose interval is a
  by-product of a larger result (`blandAltmanData`, `confusion.table`,
  `predict.Lc`). `randolphKappa` has no interval implemented and therefore
  carries neither `conf.level` nor `sides` (§8.1.2).
- **`auditMatchArg()`** — every enum formal without a `match.arg()` call
  in the body. Would have found `gkLambda`'s unmatched `method`.
- **`bedrock::auditNames()`** — the naming rules of §3.1 to §3.5, read
  from the namespace: lowerCamelCase for exported functions and formals,
  the closed list of abbreviations, the X suffix in both directions, dots
  in exported names, inherited names that are not forwarded, the names
  replaced by §13.13, and the spelling of enum values. Each package runs
  it in `tests/testthat/test-auditNames.R` against a list of accepted
  findings, each with its reason; an entry starting with `open:` is a
  name still to be decided. An entry that no longer matches a finding
  fails the test, so the list cannot outlive its reasons. What the audit
  cannot see is a word boundary that was never written (`maxlen`). Since
  0.7 it applies the narrowed collision rule of §3.2 and the capitals of
  §3.3 H, and no package carries an `open:` entry any more.
- **single-option enums** — every enum formal with exactly one legal
  value, per §4.1.

### 8.1.7 Shared files must stay byte-identical

`boot_framework.h`, `bca_helpers.h` and `extractBootArgs.R` exist in both
lumen and DescToolsX and must be identical. They were not: lumen carried an
older `boot_framework.h` without the guards, and the divergence was
invisible until the two packages produced different BCa intervals in a
degenerate case. `syncCheck()` compares the md5 sums and belongs in the
release checklist.

A shared file carries **one** concern. `checkConfLevel()` was briefly put
into `extractBootArgs.R`, which coupled a check used by 35 non-bootstrap
functions to the bootstrap argument handling — every change to one forced a
re-sync of the other. It moved to bedrock instead, which shortens the sync
list rather than lengthening it.


### 8.1.8 Bands in plot functions

A plot function may take `conf.level` **without** `sides`. This is the one
place where §4.1's "wherever an interval exists, both of its ends can be
asked for separately" does not apply, and the reason is that the object on
screen is not an interval for a parameter:

- `plotBinnedResid()` draws a band around **zero**, the reference value
  under the model. It is symmetric by construction; a one-sided version
  would have no reading, because a mean residual is evidence against the
  model in either direction.
- `plotQQ()`'s `cband` and `lines.loess()`'s `band` are the same shape:
  a pointwise band around a curve, consumed as a level and nothing else.

The distinction is not "plot vs. statistic". A plot function that reports
an interval for a parameter — a forest plot of odds ratios, say — takes
`sides` like any other. What decides it is whether the drawn band is an
interval for something estimated, or a reference region for something
assumed.

Consequences, both binding:

- `conf.level` still goes through `checkConfLevel()` (§8.1.3). The
  validation is shared even where `sides` is not.
- `auditCI()` collects every exported function with a `conf.level` formal
  and asserts that `sides` is present. These functions belong on its
  exception list, together with the reason, in the same place as the
  `alternative` cases of §4.1:

```r
.auditCIExceptions <- c(
  # bands around a reference value, not intervals for a parameter (§8.1.8)
  "plotBinnedResid", "plotCalibration", "plotQQ",
  ...
)
```


## 8.2 Numerical Behavior

- Handle extreme cases explicitly
- No implicit corrections
- Document randomized procedures, e.g. Witting
- Mention RNG dependence

## 8.3 Random Number Generation (RNG) Policy

Functions in this package may rely on random number generation
provided by R's global RNG state.

Design principles:
  1) No internal seeding
     Functions do not call set.seed() internally. The RNG state is
     entirely controlled by the user.

  2) No seeding side effects
     Functions do not set, reset or restore the RNG state, and take no
     `seed` argument. Drawing random numbers advances the state as usual;
     that is not a side effect in this sense.

     Exception: bedrock::withSeed(seed, expr) exists for exactly this
     purpose. It is called by the user, not by suite functions.

  3) Reproducibility by user control
     Users are expected to ensure reproducibility by calling
     set.seed() prior to invoking functions that involve randomness.

  4) Deterministic behaviour under fixed seed
     Given identical inputs and RNG state, functions produce
     reproducible results.

  5) Explicit documentation
     All functions involving randomness document this behaviour
     and refer users to set.seed() for reproducibility.
 
Example:
    set.seed(42)
    idx <- splitTrainTest(x)

---

# 9. Plot Functions

## 9.1 Graphics State Management

All plot functions are wrapped in `.withGraphicsState()`, with `stamp`
passed as an argument to the wrapper, not drawn manually inside it:

```r
.withGraphicsState({

  .applyParFromDots(
    ...,
    defaults = list(mar = c(bottom = 5, left = lmar, top = .marTop(main), right = 3.1))
  )

  # plotting code

}, stamp = stamp)
```

No direct `par()` calls outside `.applyParFromDots()`.

`.withGraphicsState()` only stamps if its body completes without error
(it sets an internal `ok` flag to `TRUE` after `eval.parent()` returns,
and the `on.exit()` stamp call checks that flag) - a plot that errors
partway through is never stamped. This is by design, not a bug to work
around: don't add manual stamp suppression for the error case.

**`oma`/`omi` must never be added to a `par()` save/restore list.**
`.withGraphicsState()` saves a fixed set of graphical parameters before
drawing and restores them afterward (`op <- par(keep); ...;
withr::defer(par(op))`). `"oma"`/`"omi"` must not appear in `keep` (or in
any similar save/restore list elsewhere) - merely reading them via
`par(c(...))` and writing the *same*, unchanged value back via
`par(op)` breaks an active `par(mfrow = ...)`/`layout()` grid. Confirmed
empirically:

```r
par(mfrow = c(1, 2))
op <- par(c("oma", "omi"))
barplot(1:3)
par(op)          # writes back the unchanged oma/omi - no-op in theory
barplot(4:6)     # ...but this opens a NEW page instead of filling panel 2
```

`oma`/`omi` describe the page-wide outer margin around the *entire*
`mfrow`/`layout` grid, not a per-panel setting; re-setting them via
`par()`, even to a value identical to the current one, appears to
invalidate R's internal page/layout progress on at least some graphics
devices. None of the current plot functions set `oma`/`omi` themselves
(via `defaults` in `.applyParFromDots()` or otherwise), so there is
nothing that legitimately needs saving/restoring here - if that ever
changes, the interaction with an active `mfrow`/`layout` needs to be
re-verified before adding `oma`/`omi` back to any such list.

**Stamp is currently drawn on every panel, not only the last.** With a
`par(mfrow = c(1, 2))` call, the corner stamp from `.withGraphicsState()`
is drawn after each panel - so it currently appears once per panel, not
once per page. A `.isLastPanel()` helper exists (9.2) but is **not**
wired into the stamp call as of this writing; do not assume it is in
effect, and do not document or rely on once-per-page stamping until this
is actually implemented.

## 9.2 Helper Functions

Plot functions use these internal helpers, as established in
`plotXY.R`/`plotBox.R` (reference implementations) and ported to
`plotAssoc.R`/`plotHeatmap.R`:

```text
.withGraphicsState()
.applyParFromDots()
.resolveTitle()
.marTop()
.marginLines()
.drawGrid()
.drawBox()
.useTheme           (sentinel value, not a function - see 9.3)
```

`.isLastPanel()` also exists in `utils-plot.R` (intended to detect the
last panel of an `mfrow`/`layout` grid for once-per-page stamping) but
is currently **not** called from anywhere, including
`.withGraphicsState()` - see 9.1's note on stamp-per-panel behavior.
Treat it as available-but-unused until it is actually wired in; don't
assume it is already affecting stamp placement.

`bedrock::callIf()` is used for one-off graphical elements that follow
the flexible TRUE/FALSE/NA/list pattern (see 6.3) but are not already
covered by `.drawGrid()`/`.drawBox()` - e.g. a legend
(`bedrock::callIf(graphics::legend, legend, defaults = ...)`).

`callIf()` does **not** understand the `.useTheme` sentinel - never pass
a raw, unresolved `.useTheme`-valued argument into `callIf()` directly.
Resolve it first (e.g. via `.resolveToggle()`, or by branching on
`identical(x, .useTheme)` as in `resolveCol()`, 9.3) before handing the
result to `callIf()`.

### 9.2.1 Standard Set of FRAMEWORK/FEATURES Arguments

Every plot function exposes `grid`, `box`, and `stamp` wherever the
element is geometrically meaningful for that plot type - these are not
optional extras added case-by-case, but the expected baseline API for
any new plot function. Each follows the flexible
`TRUE`/`FALSE`/`NA`/`list(...)` pattern (6.3), defaults to `.useTheme`,
and is wired through `.drawGrid()`/`.drawBox()` or
`.withGraphicsState(..., stamp = stamp)` rather than a bespoke
implementation:

```r
grid  = .useTheme,   # FEATURES
box   = .useTheme,   # STYLE
stamp = .useTheme,   # FRAMEWORK
```

"Wherever meaningful" excludes the element only when the underlying
drawing function makes it structurally impossible or redundant to offer
a toggle - not merely inconvenient to wire up:

- a panel that delegates to a base-R function with no native
  suppression path for its own frame (e.g. `spineplot()`'s
  unconditional `box()`) has no working `box` toggle, and the argument
  is documented as having no effect there rather than omitted from the
  function signature entirely (see `plot.Desc.table`'s `@param box` for
  the documented-no-op pattern in a dispatching method);
- a plot type with no rectangular coordinate frame at all (e.g.
  `plotAssoc()`, which draws cell rectangles directly with no
  `box()`/frame concept) legitimately has no `box` argument;
- `stamp` is omitted only on the inner leg of a delegation chain
  pattern, never on a function callable directly by the end user (9.5).

When in doubt, add the argument and document precisely what it does (or
doesn't) affect, rather than leaving it out silently.

## 9.3 Theme System and the `.useTheme` Sentinel

Plot functions resolve style defaults from the active theme via
`getTheme()`, not via a function call per parameter. The default value of
a STYLE argument is the sentinel `.useTheme`, never a literal color or a
computed value, so the call site can tell "use the theme" apart from "the
user explicitly chose this":

```r
plotHeatmap <- function(x,
                        col  = .useTheme,
                        box  = .useTheme,
                        stamp = .useTheme,
                        ...)
```

Inside the function, resolve `.useTheme` against `getTheme()` (for a
single, unambiguous default) or against multiple panel-specific defaults
when one shared default would not be meaningful (e.g. a dispatching
`plot.Desc.*` method covering several different panel types - a grey fill
ramp and a diverging residual palette are not interchangeable defaults
for the same `col` argument):

```r
resolveCol <- function(default) {
  if (identical(col, .useTheme)) default else col
}

colSpineDefault <- colorRampPalette(c("grey30", "grey90"))(ncolTab)
# ...
spineplot(tab, col = resolveCol(colSpineDefault), ...)
```

Theme subsetting: plot functions do not modify the theme globally, but
select the relevant subset locally:

```r
defaults = th$grid[!startsWith(names(th$grid), "group.")]
```

Theme values may define STYLE only, never STRUCTURE.

## 9.4 `main` / Title Resolution

The `main` argument follows a three-state contract, resolved via
`.resolveTitle(main, default = ...)`:

| Value | Meaning |
|---|---|
| `NULL` (default) | no title, unless the theme sets `autoTitle = TRUE`; then the title derived from the call (see below) |
| `""` / `NA` / `FALSE` | suppress the title; the top margin is compacted accordingly (`.marTop(main)` returns a smaller value) |
| any other string | used as-is |

**No title by default (decided 2026-10).** As in base graphics and
ggplot2, a plot gets a title only when asked for one: the axes already
name the variables, a title derived from the call merely repeats what
was just typed, and in reports the figure caption takes the title's
place. `setTheme(list(autoTitle = TRUE))` switches the derived titles on
for the whole session (interactive exploration, teaching). Every
function still computes its derived default and passes it to
`.resolveTitle()`; the theme decides in that one place.

Exceptions, via `.resolveTitle(main, default, always = TRUE)`: titles
that carry information shown nowhere else in the plot - the palette name
in `plot.Palette()` and the panel type in `plot.Desc.*()`.

`main` must be resolved *before* the top margin is computed:
`.marTop()` reads `NULL` as "title present". A function without a
derived title still calls `main <- .resolveTitle(main)` first.

The derived default follows "substitute magic": `match.call()` is
captured early (before the data argument is reassigned/transformed), and
the default title is built from the deparsed expression(s) the caller
actually wrote, not from variable names inside the function:

```r
mc <- match.call()

.withGraphicsState({
  main <- .resolveTitle(main, default = deparse(mc$x))   # single-argument functions
  # or, for a y ~ x pair:
  main <- .resolveTitle(main, default = paste(deparse(mc$y), "~", deparse(mc$x)))
  ...
})
```

`mc <- match.call()` is placed *before* `.withGraphicsState()`, at the
same point in every function, for consistency and so it captures the
original argument expressions before any internal reassignment
(transpose, reorder, etc.).

Dispatching `plot.Desc.*` methods that have no `y ~ x` formula pair at
their level (e.g. a table built outside a formula) have no reliable
source for separate "x" and "y" names; do not invent one. Use whatever
single name is actually available (e.g. `x$meta$xname`), optionally with
a panel-type suffix for context, rather than fabricating a placeholder
like `"y"`.

## 9.5 `stamp`

`stamp` is an explicit, documented argument on every plot function for
which a corner stamp is meaningful, defaulting to `.useTheme`:

```r
stamp = .useTheme
```

It is passed straight through to `.withGraphicsState(expr, stamp = stamp)`
- never drawn manually inside the function body.

**Nested calls:** when a `plot.Desc.*` dispatch method delegates to
another plot function that itself draws a stamp (e.g.
`plot.Desc.table()` calling `plotMosaic()`/`plotAssoc()`/`plotHeatmap()`),
the inner call passes `stamp = NA` to suppress its own stamp, so the
stamp is drawn exactly once, by the outermost `.withGraphicsState()`
after all selected panels have been drawn:

```r
plotHeatmap(tab, ..., stamp = NA)   # inside plot.Desc.table()
```

Functions that are always called directly by the end user (never
delegated to) do not need this - only the inner leg of a
delegation chain does.

**Source notes are not stamps.** A note that a data source prescribes for
published maps, such as "Kartengrundlage: © BFS, ThemaKart" (helvetia's
`stampBfs()`), states the provenance of the geometry and is a licence
condition, not the suite's corner stamp. It follows the data, not the
theme: it is drawn by default wherever the geometry comes from that source,
also for maps derived from it, it is never switched off by the theme, and
it carries no year rather than an invented one.

**Functions that own the page.** A function that sets up its own layout
and outer margins (`plotFacet()`) wraps its drawing part in
`.withGraphicsState()` like any other and sets the outer margins to zero
as the last statement of that block. The stamp then lands in the corner of
the page; drawn against the outer margins it would sit on the axis
annotation of the last panel.

## 9.6 Left-Margin Auto-Sizing

The left margin (`mar[2]`) is sized automatically from the longest of the
labels actually drawn on that axis - the y-axis label and, where the
panel draws categorical level names as axis tick labels (e.g.
`spineplot()`, `cdplot()`), those level names too - via `.marginLines()`:

```r
lmar <- max(4.1, .marginLines(tickLabels, side = 2, las = 1, pad = 1))
```

Only the axis tick-label text itself sizes the margin this way; a y-axis
*label* (`ylab`) is drawn rotated and needs roughly constant width
regardless of its string length, so it must not be mixed into the same
`strwidth()`-based comparison as the (horizontal) tick labels - doing so
overestimates the needed margin for a long `ylab` and produces an
inconsistent layout.

Functions that delegate to a base-R plotting function with its own
internal margin logic (e.g. `spineplot()`) are not exempt from this -
`spineplot()` does respect `par(mar = ...)` set beforehand via
`.applyParFromDots()`; if labels still appear clipped, the cause is
almost always that the margin was not sized from the actual labels being
drawn (e.g. a leftover fixed value), not that the underlying function
ignores `par()`.

## 9.7 Dispatching `plot.Desc.*` Methods

A `plot.Desc.*` method lives in `DescToolsX`, in the file of its class,
next to `desc.*` and `print.Desc.*`. It is a thin method: it picks the data
from the object and hands over to a plot function of `pharos`.

```r
plot.Desc.ts <- function(x, ...)
  pharos::plotTimeSeries(x$x, ...)
```

Two methods live in `pharos`: `plot.Desc.qn` and `plot.Desc.table`. They are
not thin. They draw several panel types themselves, partly with base
graphics, and belong to the layer that draws. See 3.1.1.1 for the export
this requires (`@rawNamespace export()`).

A new method goes to `DescToolsX` unless it has to draw itself. If it does,
the better answer is usually a plot function in `pharos` that the method
can call.

*Revised 2026-12-07. The earlier version placed all `plot.Desc.*` methods in
`pharos`; only these two ever were.*

For the same reason the model diagnostics of `alloy` live in `alloy`:
they need a fitted model far more specifically than they need a canvas.
A plot function outside `pharos` uses the exported helpers and is bound
by 9.1-9.5 exactly as an internal one is.




---

# 10. Amount of Output

A function that can return or print more or less of the same result takes
`output`. The argument replaces `verbose = 1/2/3`, `details = TRUE`,
`test = TRUE`, `anova = TRUE`, `returnSE = TRUE` and the like: one concept,
one name (§3.3 D).

## 10.1 Vocabulary

| Value | Meaning |
|---|---|
| `"default"` | the usual result |
| `"reduced"` | less than usual |
| `"extended"` | more than usual |

- These three words are the only ones for an amount. No `"full"`, `"short"`,
  `"restricted"`, `"detailed"`, no numbers.
- `"default"` comes first, so that `match.arg()` picks it.
- A function offers only the levels it has, usually
  `output = c("default", "extended")`. A level that would change nothing is
  not listed (the reasoning of §4.1 for single-option `method`).
- A level contains everything the one below it contains.

**Amount or form?** Where the values differ in *kind*, they are named by
what they return (§3.3 G): `"value"` / `"index"`, `"list"` / `"matrix"`,
and `"estimate"` / `"test"` for an estimator that can return an `htest`
instead (`hoeffdingD`, `kendallW`). One `output` argument never mixes
amounts and forms.

## 10.2 Estimators and other functions returning a value

`output` determines **what is returned**. It is an enum formal matched at
the top (§3.5) and stands in the data handling block, last before `...`
(§4.1).

```r
cronbachAlpha(x, conf.level = NA, sides = c("two.sided", "left", "right"),
              na.rm = FALSE, output = c("default", "extended"))
```

Where `"extended"` returns a list, the estimate is the element `est`, not
the name of the measure (`krippAlpha`, `percAgreement`).

## 10.3 Objects with a print method

`output` determines **what is printed**, never what is computed. The object
is the same at every level, so the level can be chosen when printing:

```r
d <- desc(driver ~ area, Pizza)
print(d, output = "extended")
```

The constructor and the print method both take `output`, and the print
method's value wins:

```text
print(x, output = )  >  value given to the constructor  >  option  >  "default"
```

- The print method has `output = NULL`: the full vector as a default would
  hide the value stored in the object.
- The constructor stores the level in the object (`x$meta$output` for
  `Desc`, `x$output` for `TMod`).
- A constructor that reads an option has `output = NULL` as well. For
  `desc()` this is `DescToolsX.output`, set with
  `setDescToolsXOption(output = )` and resolved by `.resolveOutput()`.
  Others have the enum.
- A print method without a constructor argument has the enum
  (`print.HosmerLemeshowTest`).
- Containers (`print.Desc`, `print.Desc.list`) and wrappers (`toWrd.TMod`)
  pass `output` on.

## 10.4 `desc()` methods

Every `desc.*` method accepts `output`, also where it has a single level
so far (numeric, factor, logical, ts, numeric by group). Otherwise
`desc(data, output = "extended")` would fail on the first such column.
This is the one exception to "only the levels it has" (§10.1).

`plot.Desc.*` methods do not take `output`; they select with `which`.

## 10.5 `verbose`

`verbose` is a Boolean for progress messages of a long-running computation,
issued with `message()`. It never changes the result or what is printed.
Where the log of a computation is of interest, it is part of the result
(`findCor(output = "report")`).

*Status: adopted 2026-12-07.*

---

# 11. Documentation

## 11.1 Description vs. Details

| Section | Contains | Does not contain |
|---|---|---|
| `@description` | What the method is; statistical purpose; conceptual foundation | Comparisons; asymptotic behavior; recommendations; limitations |
| `@details` | Relations to other methods; asymptotics; power; assumptions; limitations; comparisons | The primary definition of the method |

Description remains concise and self-contained.

Comparisons between methods always belong in Details. If a comparison seems short enough for Description, that is a signal that it should be moved to Details.

**For non-statistical utility functions** (the bulk of `bedrock`, for example), "statistical purpose" and "conceptual foundation" rarely apply literally. The equivalent obligation is: Description states **why and when** someone would reach for this function, not only what it mechanically does. A one-line "converts X to Y" is not sufficient if the function's value lies in a specific, non-obvious use case — name that use case in Description, and leave mechanical/edge-case detail (exact wrapped call, caveats, boundary behavior) to Details.

```r
# too thin — only says what, not why
#' Converts an object to numeric by first coercing it to a factor and
#' then to numeric.

# correct — names concrete use cases
#' Converts an object to numeric by first coercing it to a factor and
#' then to numeric. This is useful whenever a categorical or character
#' variable needs a purely numeric stand-in -- for example, as input to
#' functions that require numeric data, or to obtain a compact,
#' deterministic small-integer code for an ordinal variable.
```

## 11.1a Roxygen Topic Naming (`@name`, `@rdname`)

### Purpose

Roxygen topic names define:

- the filename of the Rd documentation
- the grouping of related functions
- the anchor structure for pkgdown and help pages

They are **not function names** and therefore follow string-style conventions, not API naming rules.

### Naming Style

All topic names MUST use:

```text
kebab-case
```

lowercase + hyphen.

Example:

```r
@name extreme-value-moments
@rdname extreme-value-moments
```

### Allowed Binding Element

- Hyphen (`-`) → mandatory

### Forbidden Styles

The following MUST NOT be used:

| Style | Example | Reason |
|---|---|---|
| underscore | extreme_value_moments | conflicts with C++ naming |
| dot | extreme.value.moments | legacy base R style |
| camelCase | extremeValueMoments | reserved for functions |
| mixed styles | extreme-valueMoments | inconsistent |

### Structural Guidelines

Topic names should follow a semantic grouping pattern:

```text
<domain>-<concept>[-<detail>]
```

Examples:

```text
extreme-value-moments
extreme-value-distribution
extreme-value-quantiles
robust-statistics-location
robust-statistics-scale
```

### Grouping Across Functions

Multiple functions can share the same documentation topic:

```r
@name extreme-value-moments
@rdname extreme-value-moments

gumbel <- function(...) {}

@rdname extreme-value-moments

gev <- function(...) {}
```

This creates a single unified help page.

### Design Principles

- Topic names describe conceptual domains, not implementations
- Names must be:
  - short
  - descriptive
  - reusable across functions
- Prefer stable vocabulary to enable consistent grouping

### Summary

| Element | Rule |
|---|---|
| Case | lowercase |
| Separator | hyphen (`-`) |
| Style | kebab-case |
| Scope | conceptual grouping, not function naming |

## 11.1b Function Titles (`@title`)

The title is the first thing a user sees in `?functionName`, in pkgdown reference pages, and in search results. It must be:

- **concise** — one line, no trailing period
- **informative** — says what the function does, not just what it is named
- **consistent** — follows the verb/noun rule below

### Verb vs. noun rule

The choice between a verb phrase and a noun phrase depends on what the function primarily does:

| Function type | Title form | Example |
|---|---|---|
| Computes / returns a statistical measure | **Noun phrase** — name the measure | `Gini Coefficient` |
| Transforms input into output | **Verb phrase** — starts with verb | `Convert CMY to CMYK` |
| Tests a hypothesis | **Noun phrase** — name of the test | `Jarque-Bera Test for Normality` |
| Extracts something from an object | **Verb phrase** | `Extract the Response Variable from a Fitted Model` |
| Plots something | **Noun phrase** — name of the chart type | `Correlation Matrix Plot` |
| Utility / helper | **Verb phrase** | `Find Highly Correlated Variables` |

The verb/noun distinction is not arbitrary — noun phrases signal "this *is* something", verb phrases signal "this *does* something". Statistical measures, tests, and plot types are things; transformations and utilities are actions.

### Approved opening verbs for verb-phrase titles

Use these consistently rather than inventing synonyms:

```text
Add         Append      Check       Coerce
Compare     Compute     Convert     Count
Create      Detect      Extract     Find
Format      Generate    Get         List
Load        Merge       Parse       Plot
Recode      Remove      Rename      Replace
Reshape     Resolve     Set         Split
Test        Transform
```

Do not use: `Calculate` (use `Compute`), `Make` (use `Create`), `Give` (use `Return`).

### Proper nouns and eponyms

- Retain the author's name exactly as in the literature: `Cramér's V`, `Hodges-Lehmann Estimator`, `Yeo-Johnson Transformation`
- Use the possessive (`'s`) when the measure is named after a person and the possessive is standard in the literature
- Accents are mandatory where they are part of the name: `Cramér`, `Fréchet`, `Spéarman` → note: Spearman has no accent
- Hyphenated eponyms: `Breslow-Day Test`, `Cochran-Armitage Trend Test`

### Parenthetical clarifications

A parenthetical is appropriate when the function name is an abbreviation or the title alone would be ambiguous:

```text
C-Statistic (ROC AUC)
Variance Inflation Factors (VIF / GVIF)
Confidence Interval for Coefficient of Variation (CV)
```

Do not use parentheticals to add synonyms that are not needed for disambiguation.

### Scope: singular functions that return multiple results

When a function computes a collection of related measures, make the plural explicit:

```text
# too narrow — implies one measure
"Ordinal Association Measure"

# correct — signals the function returns several
"Suite of Ordinal Association Measures"
```

### What to avoid

| Anti-pattern | Example | Better |
|---|---|---|
| Repeats only the function name | `gkGamma` → "Gamma" | "Goodman-Kruskal Gamma" |
| Too vague | "Summary Statistics" | "Univariate Descriptive Statistics Summary" |
| Verb where noun fits | "Compute the Gini Coefficient" | "Gini Coefficient" |
| Noun where verb fits | "Box-Cox Lambda Optimizer" | "Estimate Optimal Box-Cox Lambda" |
| Trailing period | "Pearson Correlation." | "Pearson Correlation" |

## 11.1c `@param` and `@return` Component Description Style

Parameter names and named return components are already displayed as labels in
`?functionName` and in pkgdown reference pages. Their description text is
therefore a **continuation of the label**, not an independent sentence — it
must not repeat the subject.

**Rule: lowercase start, no leading "is a" / "are", and a final period.** This
matches base R's convention throughout `src/library/*/man/`, e.g.
`serialize.Rd`:

```text
\item{object}{\R object to serialize.}
\item{file}{a \link{connection} or the name of the file where the \R object
  is saved to or read from.}
\item{ascii}{a logical.  If \code{TRUE} or \code{NA}, an ASCII
  representation is written; otherwise (default), a binary one is used.}
\item{refhook}{a hook function for handling reference objects.}
```

```r
# correct
#' @param x a numeric vector.
#' @param rng a vector of two values or a matrix with 2 columns, defining
#'   the minimum and maximum of the range for x.

# incorrect
#' @param x Is a numeric vector.
#' @param rng A vector of two values or a matrix with 2 columns, defining...
```

**Capitalize only where grammar requires it:**

- a proper noun, acronym, or macro output at the very start (`\code{TRUE}`,
  `NULL`, a package name)
- the first word of a new sentence after a period, when the description
  spans more than one sentence (see `ascii` example above: *"a logical.
  If `TRUE` or `NA`, ..."*)

**Always end the description with a period.** This also applies when the
description is a short sentence fragment. When it contains two or more
sentences, capitalize the first word of each new sentence as usual.

**No redundant restatement of the argument name:**

```r
# incorrect — restates "warn"
#' @param warn warn if x contains non-finite values.

# correct
#' @param warn logical; if `TRUE`, a warning is issued when `x` contains
#'   non-finite values.
```

The same convention applies to named components documented under `@return`:

```r
#' @return A named numeric vector with elements:
#' \describe{
#'   \item{\code{est}}{point estimate.}
#'   \item{\code{lci}}{lower confidence interval bound.}
#'   \item{\code{uci}}{upper confidence interval bound.}
#' }
```

## 11.1d Family Overview Pages

When a single `@family` (§12.2) grows large (as a rule of thumb: **more than
5-6 functions**), the roxygen-generated "Other `<family>`:" cross-link block on
every member function's page becomes long and low-signal — it lists every
sibling function flat, with no grouping and no explanation of how they
relate. In that situation, add a dedicated **overview page**: a standalone
documentation topic, not attached to any function, that gives a curated,
narrative index of the family.

*(Revised 2026-07 from the original ~15+ figure, which turned out to already
produce unreadably long auto-generated `@seealso` blocks well before reaching
15 members — see `graphics.layout`, 9 members, flagged during a `@seealso`
audit.)*

### When to use

- The family has enough members that a flat alphabetical list stops being
  useful for orientation (new users, teaching contexts, pkgdown reference
  index).
- The family has natural sub-groups (e.g. "manipulation" vs. "information"
  functions) that aren't captured by `@family`/`@concept` alone.

Do not create an overview page for small or flat families — the
auto-generated `@family` cross-links are sufficient there.

### Naming convention

Same pattern as topic grouping in §11.1a: kebab-case,
`<domain>-overview`.

```text
string-overview
data-recode-overview
```

### Structure

The overview page is a `NULL`-documented roxygen block: it carries
`@name`, a description with a short grouped table of member functions
(one table per sub-group, if sub-groups exist), but no `@family`, no
`@export` and no function body.

```r
#' String Functions in pharos
#'
#' @description
#' pharos provides a family of functions for manipulating and inspecting
#' character strings. They fall into two groups:
#'
#' **Manipulation** — transform, extract, or reshape string content:
#'
#' | Function | Purpose |
#' |---|---|
#' | [strAbbr()] | Abbreviate strings |
#' | [strPad()] | Pad strings |
#' | ... | ... |
#'
#' **Information** — inspect properties of strings without changing them:
#'
#' | Function | Purpose |
#' |---|---|
#' | [strLen()] | String length |
#' | ... | ... |
#'
#' @name string-overview
NULL
```

### No `@param` on `NULL` blocks

An overview or interface page (`Association`, `Agreement`,
`ConfidenceIntervals`, `Formulas`) never carries `@param`. It documents no
function, so roxygen2 writes `\arguments` without `\usage`, and
`R CMD check --as-cran` reports

```text
Rd files without \usage:
\arguments should not be documented without \usage.
```

This NOTE has already led to a rejection by CRAN.

- **Explaining shared arguments:** as a `\describe{}` list in a section
  "Common arguments" of the page.
- **Inheriting them:** `@inheritParams` points to a real function, never to
  the overview page. `gkLambda()`, `contCoef()` and `spearmanCor()` inherit
  `x` and `y` from `cramerV()`.
- **`@noRd` blocks** are no source either: they produce no topic, so
  nothing can be inherited from them.

`@keywords internal` exempts a page from the check, but also removes it from
the help index. It is acceptable for a page that only serves as a source for
`@inheritParams` (`Formulas` in lumen), not for one that users are meant to
find.

*Decided 2026-12-23.*

### Linking member functions to the overview page

Each member function adds a single `@seealso` line pointing at the hub.
This is a narrow, well-defined exception to the §12.5 rule that `@seealso`
is not a substitute for `@concept` cross-linking — a single link to the
family's own hub page is not a collection of loosely related functions.

```r
#' @seealso
#' [string-overview] for an overview of all string utilities in pharos.
```

### Relationship to `@family` and `@concept`

- The overview page **replaces** `@family` for its member functions —
  once an overview page exists, member functions drop their `@family` tag
  entirely rather than keep it alongside the hub link. Carrying both
  produces a redundant, low-signal auto-generated "Other `<family>`:"
  block on every member page in addition to the curated table on the hub
  page; the hub page alone is the intended navigation surface. See the
  exemption note in §12.2.
- The overview page does not replace `@concept` — subject-matter tagging
  is unchanged and, in the absence of `@family`, carries the full
  navigational weight (CRAN's concept index, pkgdown search) on its own.
  Give it the usual care: 2–4 tags per function, drawn from the
  authoritative vocabulary in §12.3.
- The overview page's own roxygen block carries no `@family` tag either
  — there are no sibling pages left to cross-link to once the member
  functions have dropped theirs.

## 11.2 Required Sections

All exported functions must contain:

**`@param`** — for every argument: type, meaning, constraints, and default behavior. Precise enough to prevent misuse. See §11.1c for description style (capitalization and punctuation).

**`@return`** — structure and type of the returned object. For complex outputs such as lists, the most important components are described. Named component descriptions follow §11.1c.

**`@examples`** — minimal, reproducible, no external data, primary use case. Where useful: a second example for a non-default or edge case.

**`@examples`** should be deterministic → use `set.seed()` where needed.

**Result comments in `@examples`:** Showing the expected output as a
comment is optional but encouraged, especially for functions whose
return value isn't obvious from the call alone. When shown, always use
the `## [1] ...`-style format (double `#`, one space before the
bracket), matching R's own console echo — never a bare `#[1] ...`
without the space, and never a single `#`. This keeps generated-output
comments visually distinct from ordinary explanatory comments (which
use a single `#`) throughout the suite's `@examples` blocks.

```r
#' dtri(12:14, 10, 15, 12)
#' ## [1] 0.4000000 0.2666667 0.1333333
```

## 11.3 Error Handling in Documentation

Document where relevant:

- handling of missing values (`NA`, `NaN`)
- behavior at boundary values
- violation of assumptions
- warnings or errors triggered

Goal: document behavior important for correct and predictable use — not a complete enumeration of all possible errors.

## 11.4 Authorship

The package maintainer is the default author of all functions and is not explicitly mentioned in individual functions.

| Contributor type | Where to mention |
|---|---|
| Package maintainer | Only in `DESCRIPTION` |
| External contributor, significant code | `@note` of the function |
| External contributor, minor contribution | `DESCRIPTION` or `NEWS`, not per function |

**`@note` wording, graded:**

Minor contribution:

```r
#' @note
#' Parts of the code contributed by [Name].
```

Adapted contribution:

```r
#' @note
#' Based on code by [Name], adapted to conform to package standards.
```

Substantial contribution:

```r
#' @note
#' Substantially based on code by [Name], with major extensions
#' and improvements by the package author.
```

When in doubt, choose the more generous wording.

`@note` is a courtesy attribution, not a legal statement. License compatibility of external code components must be checked.

## 11.5 References

Every function implementing a named method, test, or estimator cites the primary methodological source in `@references`.

**APA-based format:**

```r
#' @references
#' Author, A. B., & Author, C. D. (Year). Title of article.
#'   \emph{Journal Name}, \emph{volume}(issue), pages.
#'   \doi{10.xxxx/xxxxx}
#'
#' Author, A. B. (Year). \emph{Title of Book}. Publisher.
```

**What to cite:**

- paper or book where the method was first formally derived
- more accessible secondary source if the primary source is difficult to access, after the primary source
- software or algorithm paper if the implementation follows a specific algorithm

**What not to cite:**

- textbooks as primary sources, unless the method originated there
- R packages or online resources as primary methodological references if a theoretical original source exists

Exception:

If the implementation is explicitly based on a package, for example an adopted algorithm, that package may additionally be referenced.

If several references are listed, the theoretical source comes first. Methods compared in Details are all referenced.

### Distinction: Implementation vs. Application

References are used **only when the function itself** represents a methodological innovation or a concrete implementation of a published method.

References are **not used** when:

- the function merely wraps existing base-R functionality
- a known method is only applied, but not implemented
- the mathematical definition is trivial or generally known, e.g. mean, variance, dummy coding
- the reference adds no direct value for understanding the function

Examples:

```text
❌ dummy() → no reference, uses contr.*
❌ wrapper around mean(), sd() → no reference
✅ custom bootstrap algorithm → reference
✅ implemented statistical test → reference
```

## 11.6 Mathematical Notation

- Use `\eqn{}` for inline math
- Use `\deqn{}` only when truly necessary
- Parameters are italicized
- Literature is referenced cleanly

## 11.7 Cross-References in Documentation

Links in roxygen text (`@param`, `@return`, `@details`, `@seealso`) follow a single criterion:

> **A reference is qualified exactly when the reader cannot call the target unqualified after `library(<pkg>)`.**

This is the documentation counterpart of §3.6. Unlike "how well known is the function", it is decidable, it gives the same answer in every file, and it can be checked mechanically.

| Target lives in | Markup | Examples |
|---|---|---|
| the documenting package itself | `[fun()]` | `[strX()]`, `[resolveFormula()]` |
| a default-attached package (`base`, `stats`, `utils`, `graphics`, `grDevices`, `methods`, `datasets`) | `[fun()]` | `[mean()]`, `[str()]`, `[head()]` |
| any other declared dependency — suite siblings included (in DescToolsX, too, see below), and base-distributed non-attached packages (§3.6a) | `[pkg::fun()]` | `[bedrock::Pizza]`, `[lumen::corCI()]`, `[MASS::ginv()]`, `[tools::Rd_db()]` |
| a package that is not declared at all | no link, plain code text | `\code{evd::rgev()}` — see §12.5 |

**Suite siblings.** Links to another suite package are **always** qualified, in every package. For most packages this follows from the criterion, since loading one suite package does not attach another. DescToolsX attaches bedrock, pharos and lumen (§2.4), so there it is an exception to the criterion: `R CMD check` wants a package anchor on links that leave the package.

What the criterion does decide in DescToolsX is the code in `@examples` and vignettes: functions and datasets of the three packages are called unqualified there (`desc(Pizza$price)`). In every other package they are qualified.

```r
# correct
#' @param ... additional arguments passed to [str()].
#' @seealso [bedrock::Pizza], [MASS::ginv()]

# incorrect — utils is attached in every session; the namespace is
# rendered literally into the help text and buys no resolvability
#' @param ... additional arguments passed to [utils::str()].

# incorrect outside bedrock and DescToolsX — bedrock is not attached;
# the reader cannot type this
#' @examples
#' head(Pizza)
```

### Why unqualified is safe for the first two rows

`[str()]` expands to `\code{\link[=str]{str()}}`, an unqualified **topic** link. It is resolved against the documenting package's own aliases first, and only then across the library. That is the intended behaviour for own functions, and harmless for attached packages as long as no local topic shares the name — which the `X` suffix convention (§3.2) makes unlikely by construction.

**Exception:** qualify a name from the first two rows if a suite topic of the same name exists, or is planned. Otherwise the link retargets silently the day that topic is added.

### A reference never justifies a dependency entry

Do not add a package to `Suggests` in order to make a link resolvable. Three reasons, in order of weight:

- It does not achieve the goal. `\link[pkg]{fun}` resolves at render time only if `pkg` is **installed** on the reader's machine; `Suggests` does not guarantee that. The dependency is real, the link still potentially dead.
- It widens the check surface. `Suggests` packages are installed under `_R_CHECK_DEPENDS_ONLY_` and on the CRAN check farms. Every entry is a way for a foreign package to break, or be archived, and turn our own check red — in exchange for a piece of text decoration.
- It misrepresents the `DESCRIPTION`. `Suggests` states what runs optionally, not what is cited.

Use `\pkg{evd}` for the package name and `\code{evd::rgev()}` for the function, both unlinked. This matches the foreign-code attribution template in §11.4.

### Machine check: `auditXrefs()`

One pass over `man/*.Rd`, extracting every `\link[=topic]{...}` and `\link[pkg:topic]{...}`, in the same spirit as `auditCI()`/`auditMatchArg()` (§8.1.6):

1. `\link[pkg:...]` where `pkg` is default-attached → must be unqualified.
2. `\link[pkg:...]` where `pkg` is not in `Imports`/`Depends`/`Suggests` → undeclared xref, convert to plain code text.
3. `\link[=topic]` that resolves neither to a local alias nor to a default-attached package → qualify it or drop the link.
4. `\link[=topic]` whose name is also an alias in a sibling suite package → report as a retargeting risk, even if it currently resolves locally.

Rules 1–3 are exactly the table above; rule 4 is the exception.

---

# 12. Family and Concepts

## 12.1 Overview

The package suite uses `@family` and `@concept` for function organization across all packages (DescToolsX, lumen, pharos, bedrock, alloy). The two tags serve strictly separated roles:

- `@family` = **functional navigation** — where does a user look for this function?
- `@concept` = **subject-matter tagging** — what is this function about?

This separation is authoritative. Do not use `@concept` for navigation, and do not use `@family` for subject-matter cross-linking.

## 12.2 `@family`

**Exactly one family per function.** No function may carry two `@family` tags.

**Exemption:** functions documented under a §11.1d overview page carry
**no** `@family` tag at all — the overview page's curated table replaces
the auto-generated cross-link list. The overview page itself carries none
either. This is the only case where a function may have zero `@family`
tags; every other exported function still requires exactly one.

### Naming convention

```text
<domain>.<category>
```

- `<domain>` — lowercase, identifies the functional area
- `<category>` — lowercase, identifies the sub-area within that domain
- Separator: dot (`.`)
- Both parts: lowercase, no camelCase, no hyphens

```r
# correct
@family assoc.ordinal
@family test.normality
@family plot.univariate
@family ci.proportion

# incorrect
@family topic.hypothesisTests   ← old style, do not use
@family assocOrdinal            ← no separator
@family assoc-ordinal           ← hyphen, not dot
```

### Decision rule

> Where would a user look for this function first?

If a function could plausibly belong to two families, assign it to the one that reflects its **primary use**, and add the secondary area as a `@concept` tag.

### Established families by package

**DescToolsX**

| Family | Contents |
|---|---|
| `assoc.agreement` | Kappa, ICC, CCC, Cronbach, rater agreement |
| `assoc.ordinal` | Gamma, Tau-a/b/c, Somers, Stuart, C-statistic |
| `assoc.nominal` | Cramér V, Phi, Lambda, Yule, mutual information |
| `assoc.continuous` | Pearson/Spearman/Polychor, Hoeffding D, partial correlation |
| `effect.size` | Cohen D/H, Glass Delta, Eta², OR, RR |
| `location` | Mean, median, mode, geometric/harmonic mean, robust location |
| `dispersion` | SD, variance, IQR, range, MAD, CV |
| `shape` | Skewness, kurtosis |
| `quantile` | Quantiles, order statistics |
| `inequality` | Gini, Atkinson, Herfindahl, Lorenz |
| `frequency` | freq, percTable, tOne, expFreq |
| `model.metrics` | MAE, RMSE, MAPE, Brier score, prediction error |
| `model.classification` | Sensitivity, specificity, confusion matrix |
| `transform` | Box-Cox, Yeo-Johnson, logSt, scaleX |
| `impute` | Imputation, outlier detection |
| `cut` | cutQ, cutAge — binning functions |
| `date.time` | Date/time extraction and arithmetic |
| `number.theory` | GCD, LCM, divisors |
| `anova` | Eta², sphericity, error terms |
| `descriptive` | desc(), abstract() |
| `utils` | Package options, conceptMap, getConcepts |

**lumen**

| Family | Contents |
|---|---|
| `test.normality` | Anderson-Darling, Lilliefors, Jarque-Bera, Shapiro-Francia |
| `test.gof` | Benford, runs test, KPSS, Bartels, von Neumann |
| `test.variance` | Levene, Siegel-Tukey, Moses, varTest |
| `test.location` | t-test, z-test, Hotelling T², Yuen, sign test |
| `test.ksample` | Cochran Q |
| `test.posthoc` | Dunn, Dunnett, Conover, Nemenyi, Scheffé, Steel, van der Waerden |
| `test.trend` | Cochran-Armitage, Jonckheere-Terpstra, Mantel, Page |
| `test.categorical` | Barnard, Breslow-Day, Woolf, Stuart-Maxwell, Lehmacher |
| `test.regression` | Breusch-Godfrey, Hosmer-Lemeshow, Le Cessie |
| `test.correlation` | corTest, corCI, Fisher Z |
| `ci.proportion` | Proportion CIs (binomCI, multinomCI, …) |
| `ci.general` | General CIs (bootstrap, MAD, mean difference, …) |
| `power` | Power and sample size |
| `distributions` | All d/p/q/r/m functions for non-standard distributions |
| `scores` | Normal scores |

**pharos**

| Family | Contents |
|---|---|
| `color.conversion` | colToHex, colToHsv, colToRgb, colToOpaque, grayScale, hexToCol, hexToRgb, longToRgb, rgbToCol, rgbToHex, rgbToLong |
| `color.space` | cmyToCmyk, cmykToCmy, cmykToRgb, rgbToCmy |
| `color.handling` | addOpacity |
| `color.lookup` | contrastCol, findCol |
| `color.manipulation` | darken, fade, lighten, mixCol |
| `color.palettes` | hcol, pal, palNames |
| `format` | fm, fmCI, style, styles, unit, unit<-, print.Unit, convUnit |
| `tables` | ftable.list |
| `geometry.conversion` | cartToPol, polToCart, cartToSph, sphToCart, degToRad, radToDeg |
| `geometry.structures` | arc, band, bezier, circle, ellipse, polygonX, regPolygon, ring |
| `geometry.transformation` | transformXY, rotate |
| `graphics.annotation` | barText, boxedText, colLegend, errBars, lines.lm, splineX, textLegend, titleRect |
| `graphics.layout` | abcCoords, axisBreak, axTicksPosixct, canvas, lineToUser, mar, polarGrid, setBackCol, spreadOut |
| `graphics.framework` | stamp |
| *(none — see `string-overview`)* | strAbbr, strAlign, strCap, strChop, strCountWords, strDist, strExtract, strExtractBetween, strIsNumeric, strLeft/strRight, strLen, strPad, strPos, strRev, strSpell, strSplit, strTrim, strTrunc, strVal, lineSep — documented under the §11.1d overview page `string-overview` instead of an `@family` tag; still `@concept string-manipulation` / `string-inspection` |
| `html` | htmlHat, htmlBar, `%_%`, asHtml, asImg, toHtmlTable, preview, preview.html |
| `plot.bivariate` | plotAssoc, plotBag, plotBubble, plotCor, plotDens2D, plotHeatmap, plotHexbin, plotMosaic, plotXY |
| `plot.distribution` | plotFun, plotProbDist, shade |
| `plot.s3` | plot.BlandAltman, plot.Desc.qn, plot.Desc.table, plot.Lc |
| `plot.special` | plotBinaryTree, plotCirc, plotMiss, plotPolar, plotPropCI, plotTernary, plotTimeSeries, plotTreemap, plotWeb |
| `plot.univariate` | plotArea, plotBar, plotBox, plotCatDist, plotDens, plotDensBox, plotDot, plotECDF, plotFreqDist, plotLines, plotQQ, plotRidge, plotViolin |
| `theme` | getTheme, resetTheme, setTheme |

**Verified against source, 2026-07 pass** (this table now reflects `@family` tags actually present in the `.R` files, not intent):

- `graphics.utils` was split into three by actual function purpose: `graphics.annotation` (draws a labeled/informative element onto an existing plot), `graphics.layout` (positioning/coordinate/margin infrastructure, including `canvas` and `polarGrid`, which source still tagged bare `geometry` despite this doc previously claiming they'd been merged), and `graphics.framework` (`stamp`, the one function wired into virtually every plot via `.withGraphicsState()`). Two former members were reclassified out of the graphics domain entirely: `degToRad`/`radToDeg` → `geometry.conversion`, `unit` → `format` (both already listed correctly elsewhere in this table — the source tags just hadn't been updated to match). `lineSep` (console separator string, no plot involvement) moved to the string-overview group.
- `color.changing` renamed to `color.manipulation` (verb-gerund broke the noun pattern of sibling `color.*` families; `color-manipulation` was already the `@concept` in use, and matches the established `string-manipulation`/`string-inspection` precedent).
- `color.space` (`cmyToCmyk, cmykToCmy, cmykToRgb, rgbToCmy`) existed correctly tagged in source but was never added to this table — added now.
- `tables` (`ftable.list`) — this table previously listed it under a `frequency` family that doesn't exist in source; the actual tag is `tables`.
- `plot.distribution` previously listed only `shade`; `plotFun` and `plotProbDist` were incorrectly listed under `plot.univariate` in this table but are actually tagged `plot.distribution` in source — moved.
- `html` previously listed `notation` (not a real function — a descriptive label, removed) and `preview.html` (an S3 method of `preview()`, which is tagged `graphics.utils`, not `html` — removed pending the `preview` decision below; since 2026-10 back in `html`, see below).
- Four `topic.graphics` (`plotBubble`, `plotDens`, `plotDens2d`, `plotRidge`) and one `inequality` (`plot.Lc`) leftover pre-redesign tags were found and removed — each had a second, already-correct tag in the same roxygen-grouped doc topic, so no reassignment was needed, just deletion of the stale duplicate.
- `hexToRgb` carried a stray bare `@family color` (typo from before the initial family redesign) — corrected to `color.conversion`.
- **Open gap, not resolved:** `as.CI`/`isCI` (`as.ci.R`) carry no `@family` tag at all in source, despite this table historically listing a `ci.general` family for them. Either the tag needs adding or the row should be dropped — flagging rather than deciding.
- **Resolved 2026-10:** `preview` (and `preview.html`) moved to `html`. Its reason for existing is the `html` class — a `print()` method there would clash with htmltools — and `html` is its only dedicated method; the default method merely calls `print()`. `graphics.utils` is retired; no function carries it any more.

`color.lookup` (findCol) and the `geometry` bare family (canvas, polarGrid — now correctly in `graphics.layout`, not merged into the old `graphics.utils` as this doc previously and inaccurately claimed) were resolved during the initial family pass: `color` and `geometry` had been used both bare and with `.`-subcategories for the same domain, which no other package in the suite does — a domain is either fully bare (`theme`, `format`, `tables`) or fully `.`-categorized (`color.*`, `geometry.*`), never mixed.

With the threshold now at 5-6 (revised 2026-07, see §11.1d), considerably more families qualify for an overview page than before: `plot.univariate` (13), `color.conversion` (11), `graphics.layout` (9), `plot.bivariate` (9), `plot.special` (9), `graphics.annotation` (8), `geometry.structures` (8) all now exceed it — previously only `graphics.utils` (25) was flagged. None of these have overview pages yet; all deferred pending prioritization.



**bedrock**

| Family | Contents |
|---|---|
| `combinatorics` | combN, combPairs, combSet, pairApply, permn, … |
| `data.append` | appendEnum, appendRowNames, appendX, multMerge |
| `data.coerce` | bin, chr, int, nchr, num, … |
| `data.equal` | allDuplicated, allIdentical, compareDataFrames |
| `data.inspect` | strX |
| `data.interval` | between, the 8 range operators, intervals, overlapSize, overlaps, distance, %:%, %::% |
| `data.missing` | completeColumns, countCompCases |
| `data.order` | binaryTree, revX, sortX |
| `data.predicate` | flags, isDichotomous, isEuclid, isLowCardinality, isNumeric, … |
| `data.print` | columnWrap, printCharMatrix |
| `data.recode` | asBinary, combLevels, dummy, mReplace, nf, … |
| `data.reshape` | collapseTable, long-wide-reshape, splitAt, splitX, toLong, … |
| `data.resolve` | resolveContingency, resolveFormula, resolveGroups |
| `datasets` | Cards, Pizza, Roulette, Tarot, courseData |
| `date.format` | asCDateFmt |
| `file.io` | parseSasDatalines, pdfManual, peekFile |
| `file.path` | buildPath, urlExists, findDownload, isFilePath, isUrl, … |
| `label.attrs` | keepAttr, label, label<-, removeAttr, renameX, … |
| `label.import` | dataDescription, openDataObject |
| `math.basic` | closest, crossProd, crossProdN, dotProd, roundTo, … |
| `math.geometry` | ptInPoly |
| `math.precision` | frac, maxDec, nDec, prec, precision |
| `math.transform` | linScale, logit, logitInv, percentRank, rankX, … |
| `number.baseconv` | baseToBase, binToDec, decToBin, decToHex, decToOct, … |
| `number.theory` | digitSum, divisors, factorize, fibonacci, gcd_lcm, … |
| `pkg.args` | callIf, extractArgs, getDotsArg, mergeArgs, recycle |
| `pkg.funinfo` | funArgs, funCalls, funKeywords, funList, rdLabels, … |
| `string.encoding` | asciiToChar, charToAscii |
| `string.transform` | mGsub, strSplitToCol, strSplitToDummy |
| `vector.na` | coalesceX, isNA, locf, naIf, naReplace |
| `vector.reshape` | setLength, trim, vRot, vShift |
| `vector.utils` | nz, unwhich |
| `vector.window` | midx, moveAvg, quot |

Superseded a flat, pre-redesign taxonomy (`data.manipulation`, `data.inspection`, `vector.ops`, `math.utils`, `file.utils`, `label.utils`, `data.utils`, `utilities`, `string.utilities`, `table.utils`) that grouped 15–30+ unrelated functions per family, producing unusable "Other X:" cross-link blocks. See §12.6 for the process used to split it and for the verification step that must accompany any future family rename or merge.

**alloy**

| Family | Contents |
|---|---|
| `modelling` | fitMod, logitFirth, predict.FitMod, predictSql, predictors, print.FitMod, plot.FitMod, classification-metrics, regression-metrics |
| `model.comparison` | tMod, tModSummary |
| `roc` | roc, confint.roc, rocTest, bestCut, lift |
| `tree` | bestTree, cParam, leafRates, node, rules, splits, plot.rpart |
| `data.split` | splitTrainTest, crossVal |
| *(none — see `regression-overview`)* | coefCI, pseudoRSq, rSq, coefDiffCI, vif, model.matrix.gls, refLevel, response, varImp, plot.varImp |
| *(none — see `model-diagnostics-overview`)* | plotBinnedResid, plotCalibration, quantileResid, plotInfluence, plotSeparation, plotPartialResid, binnedResid, panelBinnedResid |

*Verified against the `@family` tags in source, 2026-12-23 (alloy
0.0.0.932 with the corrections of that day). `regression.utils` was retired
in favour of its overview page.*


**helvetia**

| Family | Contents |
|---|---|
| `swiss.register` | gemeinde, gemeindeMutationen, raumgliederung, praemienregion, kanton |
| `swiss.statistics` | popGemeinde, popKanton, popBalance, stdPop, stdPopCH, arealGemeinde, noas |
| `swiss.geometry` | geoGemeinde, geoBezirk, geoKanton, geoThemakart, geoGewaesser, themakartSets |
| `swiss.map` | plotMap, addGewaesser, stampBfs |
| `swiss.spatial` | combineRegions, neighbours, locate, geocode |
| `swiss.source` | sourceInfo, cacheList, cacheClear |

The package-level help page `helvetia-package` serves as the overview of
all six families (§11.1d). `swiss.statistics` has seven topics and thus
passes the threshold of §11.1d; it keeps its family because the package
page already is its overview.

helvetia does not depend on bedrock. It mirrors `isNone()` and
`checkFlag()` as internal `.isNone()` and `.checkFlag()`; these follow
the bedrock versions and are replaced by imports once helvetia takes
bedrock as a dependency.


## 12.3 `@concept`

Each function should have **2–4** `@concept` tags.

### Naming convention

- **Singular** — concepts describe a subject area, not a set of instances
- **kebab-case** — lowercase, hyphen-separated
- **No redundancy** with the family name — if `@family assoc.ordinal` already says it, do not add `@concept ordinal-association`

```r
# correct
@concept rank-correlation
@concept confidence-interval
@concept robust-statistic
@concept extreme-value

# incorrect
@concept ordinal_association    ← underscore
@concept Robust Statistics      ← uppercase
@concept descriptive-statistics ← too generic, banned
@concept data-manipulation      ← too generic, banned
@concept graphics               ← too generic, banned
@concept plot                   ← redundant with family
```

### Banned concepts (too generic)

These concepts were rejected because they appear in 50+ functions and provide no navigational value:

```text
descriptive-statistics
data-manipulation
graphics
plot
association-measures   (outside assoc.* families)
package-utilities
```

### Three orthogonal axes

Concepts should be drawn from three complementary axes. A well-tagged function typically has one concept from each relevant axis:

**A — Subject area / domain**
```text
agreement          correlation        regression
classification     reliability        inequality
information-theory number-theory      geometry
```

**B — Data type / scale**
```text
ordinal            nominal            binary
continuous         multivariate       time-series
```

**C — Method / technique**
```text
bootstrap          confidence-interval  effect-size
goodness-of-fit    transformation       imputation
nonparametric      robust-statistic     variance-stabilization
feature-selection  prediction-error     calibration
```

### Authoritative concept vocabulary

The following concepts are approved and in use across the suite. Use these exact spellings:

```text
agreement                   annotation                  anova-effect-size
association-measure         asymmetric-association      attribute
autocorrelation             bar-chart                   binary
binary-association          binary-outcome              binning
bivariate                   bootstrap                   boxplot
caching                     calibration                 canton
categorical-agreement       categorical-test            categorization
chi-square-based            choropleth                  classification
color                       color-conversion            combinatorics
concentration-index         concordance                 confidence-interval
confusion-matrix            correlation                 dataset
date-time                   demographics                density
dispersion                  distribution-function       distribution-summary
distribution-visualization  dotchart                    dummy-coding
effect-size                 exact-test                  extreme-value
factor-handling             feature-selection           finance
formatting                  formula                     frequency-table
geocoding                   geometry                    goodness-of-fit
health-insurance            historicisation             homogeneity
html                        hydrography                 hypothesis-test
imputation                  inequality                  information-theory
internal-consistency        interrater-agreement        introspection
k-sample                    label                       land-use
latent-variable             line-chart                  location
location-test               machine-learning            map
merge                       method-comparison           missing-value
model-evaluation            modelling                   multicollinearity
multiple-testing            multivariate                municipality
nomenclature                nominal                     nonlinear-association
nonlinear-mean              nonparametric               normality-test
number-formatting           number-theory               numeric-conversion
numerical-methods           order-statistic             ordering
ordinal                     outlier-detection           palette
parametric                  pattern-matching            phonetic-encoding
population                  post-hoc                    power
prediction                  prediction-error            programming
proportion                  quantile                    randomness
range                       rank-correlation            rater-data
regional-classification     regression                  regression-diagnostics
reliability                 reproducibility             reshape
robust-statistic            roc                         sample-size
sampling                    scatterplot                 shape
source-metadata             spatial-data                standardization
string-inspection           string-manipulation         summary
table                       table-summary               theme
time-series                 transformation              tree
trend-test                  type-test                   variance-analysis
variance-component          variance-stabilization      variance-test
```

### Recently added concepts

- helvetia (2026-10-16): `municipality`, `canton`, `historicisation`
  (register stands and their changes over time), `regional-classification`,
  `population`, `land-use`, `nomenclature` (code lists such as NOAS04 or
  the cantons), `health-insurance`, `spatial-data`, `map`, `choropleth`,
  `hydrography` (lakes and rivers), `geocoding`, and for the source
  infrastructure `caching`, `source-metadata`, `reproducibility`. Together
  with the existing `demographics`, `geometry`, `annotation` and
  `missing-value`.
- `string-inspection` — added for pharos's `string` family to separate functions
  that measure or test a string (`strCountWords`, `strDist`, `strIsNumeric`,
  `strLen`, `strPos`) from those in `string-manipulation` that change one
  (`strAbbr`, `strPad`, `strSplit`, ...). Same relationship as
  `distribution-function` vs. `distribution-summary` below.
- `pattern-matching` — regex-driven search/extract/split functions
  (`strExtract`, `strExtractBetween`, `strPos`, `strSplit`, `strVal`).
- `phonetic-encoding` — added specifically for `strSpell` (NATO/Morse
  encoding); narrow on purpose, not intended for reuse outside that function
  unless a genuinely similar case arises.

### Special cases

**`distribution-function` vs. `distribution-summary`**

- `distribution-function` — d/p/q/r/m functions in lumen (computational)
- `distribution-summary` — plot functions and quantile summaries (descriptive)

**`programming` vs. `introspection`**

- `introspection` — `funArgs`, `funCalls`, `funKeywords`, `funList`, `getRdLabels`, `rdTitle`  
  (functions that inspect other functions or the R session)
- `programming` — `callIf`, `mergeArgs`, `extractArgs`, `buildPath` and similar  
  (functions that assist in writing packages or calling functions programmatically)

**`modelling` vs. `model-evaluation`**

- `modelling` — model fitting: `fitMod`, `predict.FitMod`, tree functions, `splitTrainTest`
- `model-evaluation` — assessing model quality: ROC, Brier, pseudo-R², VIF, tMod, RMSE, calibration

**`association-measure`**

Retained as a cross-cutting concept tag **only within `assoc.*` families**. Do not use it outside these families.

## 12.4 Families vs. Concepts — summary

| Feature | `@family` | `@concept` |
|---|---|---|
| Cardinality | exactly one | 2–4 |
| Purpose | functional navigation | subject-matter tagging |
| Structure | `domain.category` | flat, singular, kebab-case |
| Stability | high — changes require suite-wide update | flexible — can be extended |
| Redundancy | never redundant with `@concept` | never redundant with `@family` |

## 12.5 `@seealso`

`@seealso` is reserved for close functional relationships: direct alternatives, or helper functions typically used together. It is not a substitute for `@concept` cross-linking.

### External packages not in `Imports`/`Suggests`

The general rule for cross-references is §11.7; this section covers the one row of its table where the answer is *no link at all*.

It is legitimate to point to a function in another CRAN package as an alternative or complement (e.g. a faster or more general implementation), even when that package is not a dependency. In that case, reference it as **plain code text**, not as a validated `\link[pkg]{fun}`:

```r
# correct — plain code text, nothing to validate at check time
#' @seealso \code{zoo::rollmean()}, \code{forecast::ma()}

# incorrect — creates a checked cross-reference to a package that
# might not be installed, and that R CMD check will flag if the
# topic can't be resolved
#' @seealso \code{\link[zoo]{rollmean}}
```

Reserve real `\link[pkg]{fun}` markup for packages that are actually declared in `Imports`, `Suggests`, or `Depends` (where the topic is guaranteed to be resolvable), or for base-distributed packages (`base`, `stats`, `utils`, ...). A package mentioned only in prose carries no such guarantee — and CRAN packages do get orphaned or archived (check for "email to maintainer is undeliverable" on the package's CRAN page before naming it at all). Adding a `Suggests` entry to make such a link resolvable is not an option — see §11.7.

## 12.6 Family/Concept Rollout Verification

When renaming, splitting, or merging `@family` values across a package (as opposed to fixing a single function), the rename is not complete until it has been verified mechanically — memory of "which functions I already touched" is not reliable at package scale. Two concrete gaps that shipped silently in exactly this way:

- Three functions still carried a pre-redesign `@family` value (`data.manipulation`, `data.inspection`, `data.utils` as old-taxonomy names) after the bedrock family redesign was believed complete.
- 94 of ~150 documented functions carried only 1 `@concept` tag, violating the 2–4 minimum from §12.3, discovered only by a package-wide script pass, not by review.

**Checklist for any family/concept rollout:**

1. `grep -rn "@family <old-name>"` across all `.R` files — zero hits required before considering the rename done.
2. Script-count `@concept` tags per roxygen block (not per file — files with multiple `@rdname`-grouped functions need per-block counting); flag any block outside the 2–4 range.
3. Re-run both checks after any manual correction pass, since fixing one violation can silently reintroduce another (e.g. a duplicate concept skipped during insertion).

These checks are cheap to script and expensive to skip — do them as a matter of course, not only when something looks off.

---

# 13. DescToolsX — Core Vocabulary

## 13.1 Data Structure

| Meaning | Name | Comment |
|---|---|---|
| Vector, primary input | `x` | Standard |
| Second vector | `y` | Standard |
| Data frame (data set) | `data` | as in `lm`, `ggplot` |
| Matrix in matrix algebra | `m` | §3.3 (H) |
| Fitted model | `fit` | plot functions included |
| Observed reference values | `ref` | the prediction is `x` |
| Formula | `formula` | Base-R compatible |
| File path / connection | `file` | as in `readLines`, `saveRDS` |

## 13.2 Grouping and Structure

| Meaning | Name |
|---|---|
| Grouping variable | `groups` |
| Number of groups | `nGroups` |
| Strata | `strata` |
| Cluster | `cluster` |

## 13.3 Weights and Subsetting

| Meaning | Name |
|---|---|
| Weights | `weights` |
| Subset | `subset` |

## 13.4 Statistics / Inference

| Meaning | Argument | Return component |
|---|---|---|
| Confidence level | `conf.level` | attribute `conf.level` |
| Significance level | `sig.level` | – |
| p-value | – | `p.value` |
| Test statistic | – | `statistic` |
| Degrees of freedom | `df` (`df1`, `df2`) | `parameter` (htest), otherwise `df` |
| Point estimate | – | `estimate` (htest), `est` (CI vector) |

Names established by `stats` are adopted unchanged; see §3.4 (Return
Values). `sides` and `method` are defined in §4.1 and §3.5.

## 13.5 Method Control

| Meaning | Name |
|---|---|
| Interval method | `method` |
| Estimator among several of the same quantity | `estimator` |
| Difference function / measurement level | `metric` |
| Bootstrap interval type (through `...`) | `type` |
| Fitting function or backend selected by name | `engine` |

`method` is reserved for the interval method — see §3.5. `type` is
reserved for the bootstrap interval type and must not be used as a formal
for anything else.

Both reservations apply to estimators and CI functions only (§3.5).

`engine` names the key of a registry of fitting functions:
`fitMod(formula, data, engine = "logit")`. It is not `model`, `method` or
`type`, because the function hands its dots on to the fitters, and many of
them have arguments of exactly these names (`lm(model = )`,
`glm(method = )`, `svm(type = )`). The result carries the key as
`fit$engine`.


## 13.6 Simulation / Bootstrap

| Meaning | Name |
|---|---|
| Iterations, resamples, permutations | `R` |
| Count of anything else | prefix `n` (`nBins`, `nPoints`) |

## 13.7 Order / Range

| Meaning | Name |
|---|---|
| Sorting / ordering | `order` |
| Columns or keys to sort by | `by` |
| Value range | `range` |
| Decreasing | `decreasing` |

## 13.8 Missing Values

| Meaning | Name |
|---|---|
| Remove NA | `na.rm` |
| NA position | `na.last` |

## 13.9 Plotting

| Meaning | Name |
|---|---|
| Color | `col` |
| Symbol | `pch` |
| Line width | `lwd` |
| Line type | `lty` |

## 13.10 Boolean Flags

| Type | Prefix |
|---|---|
| Display | `show*` |
| Use | `use*` |
| State | `is*` |
| Possession / availability | `has*` |
| Return structure | `return*` |

## 13.11 Intervals

| Meaning | Name |
|---|---|
| Left boundary closed | `leftClosed` |
| Right boundary closed | `rightClosed` |

## 13.12 Output

| Meaning | Name |
|---|---|
| p-value | `p.value` |
| Statistic | `statistic` |
| Point estimate (CI vector) | `est` |
| Lower CI | `lci` |
| Upper CI | `uci` |
| Confidence interval (htest) | `conf.int` |
| Output representation (argument) | `output` |
| Amount of output (argument) | `output`: `"default"`, `"reduced"`, `"extended"` (§10) |

## 13.13 Forbidden Names

Do not use:

```text
df, dat  for data            -> data
grp                          -> groups (g in k-sample tests)
w                            -> weights
level                        (clashes with levels)
alpha                        -> sig.level (significance), opacity (colour)
color, cols                  -> col
obs, resp                    -> ref
num*     as a count prefix   -> n*
pValue, testStatistic        -> p.value, statistic
verbose, details             -> output (amount of output, §10)
```
