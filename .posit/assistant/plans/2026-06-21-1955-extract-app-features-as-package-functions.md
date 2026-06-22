# Plan: Extract App Features as Package Functions

## Context

The msmarkr package already exports 36 functions from `R/*.R`. However, the Shiny app in `inst/shiny-app/` still sources 13 module files that **redefine** many of the same functions, plus several functions that exist only in the app and should be promoted to the package.

The goals are:
1. Move app-only analysis functions into the package (`R/`)
2. Stop sourcing redundant module files that duplicate package functions
3. Clean up `global.R` accordingly

---

## Part A: Move app-only functions to the package

### A1. `Grpcomp` → new file `R/group_comparison.R`

- **Currently in**: `global.R` + `inst/shiny-app/groupComparison.R`
- **What it does**: Creates Venn, Euler, or UpSet diagrams comparing feature presence/absence across sample groups
- **Used in server.R**: lines 1739, 1744
- **Action**: Create `R/group_comparison.R`, add roxygen docs, `@export`
- **New dependencies to add to DESCRIPTION Imports**: `limma`, `eulerr`, `UpSetR`, `RColorBrewer`

### A2. `compare_mt` → new file `R/compare_mt.R`

- **Currently in**: `global.R` + `inst/shiny-app/mtComparison.R`
- **What it does**: Fuzzy-joins two marker tables using m/z, RT, DT/CCS tolerance windows (data.table non-equi joins)
- **Used in server.R**: line 2893, 2895
- **Action**: Create `R/compare_mt.R`, add roxygen docs, `@export`
- **Dependencies**: `data.table` (already in Imports)

### A3. All `pfas_*` functions → new file `R/pfas_analysis.R`

- **Currently in**: `inst/shiny-app/pfasAnalysis.R` (545 lines, 15+ functions)
- **What it does**: Complete PFAS screening workflow — feature extraction, CCS library matching, Kendrick homologous series detection, confidence scoring, and 6 visualization functions
- **Used in server.R**: `pfas_analyze_markertable()` (master function), plus `pfas_score_plot`, `pfas_kmd_plot`, `pfas_ccs_plot`, `pfas_series_plot`, `pfas_3d_plot`, `pfas_kaufmann_plot`, `pfas_default_repeating_units`, `pfas_default_ccs_library`, `pfas_all_repeating_units`
- **Action**: Copy `pfasAnalysis.R` into `R/pfas_analysis.R`, add roxygen docs, export public functions
- **External data**: References CSV library files from an external `FlouroMatch_IM_V2` directory. The default path functions (`pfas_default_repeating_units`, `pfas_default_ccs_library`) should be updated to also check `system.file("extdata", ..., package = "msmarkr")` as a fallback, so that if/when library files are bundled with the package, they're found automatically.
- **Functions to export**: `pfas_analyze_markertable`, `pfas_prepare_features`, `pfas_apply_library_matches`, `pfas_add_kendrick_series`, `pfas_score_features`, `pfas_score_plot`, `pfas_kmd_plot`, `pfas_ccs_plot`, `pfas_kaufmann_plot`, `pfas_series_plot`, `pfas_3d_plot`
- **Internal helpers (not exported)**: `pfas_first_col`, `pfas_numeric`, `pfas_mass_from_formula`, `pfas_flag_order`, `pfas_default_repeating_units`, `pfas_default_ccs_library`, `pfas_all_repeating_units`, `pfas_load_repeating_units`

### A4. `checkAnalysis` + `custom.make.unique` → new file `R/unifi_utils.R`

- **Currently in**: `global.R` + `inst/shiny-app/unifiAnalysisData.R`
- **What they do**: Validate UNIFI analysis sample names match loaded marker table; make duplicate sample names unique
- **Used in server.R**: `checkAnalysis` on lines 393, 400; `custom.make.unique` not directly used in server.R but called by `checkAnalysis`
- **Action**: Create `R/unifi_utils.R`, add roxygen docs, `@export`

---

## Part B: Remove redundant module files from sourcing

Every module file below contains **only** standalone function definitions (zero Shiny-specific code). After `library(msmarkr)` loads the package versions, sourcing these files **overwrites** the package functions with their older app copies. This should stop.

| Module file | Functions defined | Already in package? | Action |
|---|---|---|---|
| `loadData.R` | `markertablePrep`, `markertablePrepRds`, `markertablePrepMzmine`, `markertableMelt`, `sampleChoice` | Yes (under new names); `sampleChoice` is dead code | Remove `source()` |
| `kendrick.R` | `kendrickMassCalc`, `calcKendrick`, `kendrickComp`, `kendrickPlot`, `ka_kendrickPlot` | Yes, all 5 | Remove `source()` |
| `rawPlot.R` | `plotly2Dscattergl` | Yes | Remove `source()` |
| `plotly3D.R` | `plotly3Dscatter` | Yes | Remove `source()` |
| `pca.R` | `pcaCalc`, `pcaIndPlot`, `screePlot`, `pcaVarPlot`, `pca3dIndPlot` | Yes, all 5 | Remove `source()` |
| `oplsda.R` | `oplsCalc` (monolithic, 312 lines) | Yes (split into 4 functions in package) | Remove `source()` |
| `summaryStats.R` | `NbMarker`, `totalIntensity`, `distribution`, `Propaverage`, `Propmedian`, `summaryBoxplots`, `peaknumber`, `peakintensity` | Yes (first 6); `peaknumber`/`peakintensity` are dead code (unused in server.R) | Remove `source()` |
| `preprocessing.R` | `repfilter`, `substractblank`, `ISNormalization`, `TINormalization` | Yes, all 4 | Remove `source()` |
| `foldChange.R` | `fcValuesCalc`, `fcPlotGen`, `fcpropPlot` | Yes, all 3 | Remove `source()` |
| `groupComparison.R` | `Grpcomp` | After A1 | Remove `source()` |
| `mtComparison.R` | `compare_mt` | After A2 | Remove `source()` |
| `pfasAnalysis.R` | 15+ `pfas_*` functions | After A3 | Remove `source()` |
| `unifiAnalysisData.R` | `checkAnalysis`, `custom.make.unique` | After A4 | Remove `source()` |

**The module files themselves are not deleted** — they remain as reference. Only the `source()` calls in `global.R` are removed.

---

## Part C: Clean up `global.R`

After Parts A and B, `global.R` should be updated to:

1. **Remove** all 13 `source()` calls for the redundant module files listed above
2. **Keep** `source("modules.R")` (Shiny download/save modules — genuinely app-specific)
3. **Keep** `source("degradationProducts.R")` (Shiny module wrapping the package function)
4. **Remove** inline function definitions: `Grpcomp`, `compare_mt`, `custom.make.unique`, `checkAnalysis` (now in package)
5. **Keep** `makeNodes` (jsTree UI utility, too app-specific for the package)
6. **Keep** `%then%` operator
7. **Keep** all `library()` calls (still needed as discussed)
8. **Keep** degradation dev-mode loading logic

---

## Part D: Update DESCRIPTION

Add new Imports for functions moved in Part A:

- `limma` — used by `Grpcomp` for `vennCounts`/`vennDiagram`
- `eulerr` — used by `Grpcomp` for Euler diagrams
- `UpSetR` — used by `Grpcomp` for UpSet plots
- `RColorBrewer` — used by `Grpcomp` for color palettes

Add `R/group_comparison.R`, `R/compare_mt.R`, `R/pfas_analysis.R`, `R/unifi_utils.R` to the `Collate` field.

---

## Implementation order

1. A1–A4: Create the four new `R/*.R` files with roxygen docs and `@export` tags
2. D: Update DESCRIPTION (add Imports, update Collate)
3. Run `devtools::document()` to regenerate NAMESPACE
4. B: Remove `source()` calls from `global.R` for all 13 redundant module files
5. C: Remove inline function definitions from `global.R`
6. Verify server.R function names all match the package exports (already mostly done)
