# nfhs5 0.1.0

* Initial CRAN submission.
* `nfhs5_download()` downloads the NFHS-5 Stata files from the DHS Program
  with your DHS account (through `rdhs`). If the account has only one
  project, the function finds it. If there is no login in the environment,
  it asks for the login and can save it in a file that only the user can
  read.
* The command-line tool `nfhs5` does the download and the build:
  `nfhs5 setup <dta_dir> <out_dir>`. `nfhs5_install_cli()` puts it on your
  `PATH`.
* `nfhs5_weighted_mean()` calculates weighted means and percentages in
  DuckDB, with a different denominator for each expression.
* `nfhs5_birth_history()` gives each birth with the sex of the earlier
  children. `nfhs5_sex_ratio()` changes a proportion of boys to boys for each
  100 girls.
* `nfhs5_plot_map()` has a `facet` argument for small multiples.
* `nfhs5_cdc_date()` and the `cdc_date()` SQL macro convert century-day codes
  (for example `hv008a`) to dates.
* `nfhs5_build()` builds each recode that it finds under `dta_root`, in the DHS
  folder layout or in a flat folder (file names in any case). One recode is
  sufficient.
* `nfhs5_build()` converts the NFHS-5 Stata files from the DHS Program into
  Parquet with a labels database. `nfhs5_connect()` opens them for queries.
* `nfhs5_build()` has a `max_memory` limit (default `"6GB"`). It stops before
  it reads data if `chunk_bytes` and `memory_limit` can use more memory than
  this limit.
* Variable discovery with `nfhs5_find()`, `nfhs5_codebook()`,
  `nfhs5_var_manifest()`, and the verbatim questionnaire text in
  `nfhs5_questions()`.
* Survey estimation with `nfhs5_svydesign()` and `nfhs5_svyby()`.
* `nfhs5_factsheet()` calculates the 126 percentage indicators of the NFHS-5
  state and district fact sheets. We compared each indicator with the
  published values. `nfhs5_fertility()` and `nfhs5_child_mortality()`
  calculate fertility and early childhood mortality rates with the DHS
  methods (both give the number in a `rate` column).
* `nfhs5_explain()` shows how the package calculates a fact sheet indicator:
  who is counted, what counts as yes, and how many cases each rule keeps and
  removes. Indicators have readable names (`"stunting"`, `"anaemia_children"`)
  that `nfhs5_factsheet()` also accepts.
* `nfhs5_plot_month_radar()` draws monthly shares around the calendar.
  `nfhs5_plot_month_heatmap()` shows them as a row-clustered heatmap (all
  palettes). `nfhs5_region()` puts states into the six NFHS-5 regions.
  `nfhs5_month_share()` accepts survey weights (`wt`). New article
  "Marriage and Cohabitation" on the package website.
* New vignette "Getting Started: How NFHS-5 Was Sampled, and Why Weights
  Matter" for readers who are new to survey analysis.
* State names use the canonical spellings that all indiastack packages
  use (for example "Delhi", "Dadra & Nagar Haveli & Daman & Diu"). All
  value-label lookups (`nfhs5_decode()`, `nfhs5_val_labels()`,
  `nfhs5_codebook()`) give these names for `v024`, `hv024` and `mv024`.
  `nfhs5_state_label()` converts codes or other spellings.
* `nfhs5_svydesign()` accepts the men's recode and has a `weight` argument
  for the domestic violence, state-level and men's subsample weights.
  It does not set `options(survey.lonely.psu)`. If this option is not set,
  it shows one reminder. `nfhs5_svyby()` uses `"adjust"` for its own call
  if the option is not set.
* `nfhs5_connect()` gets its DuckDB thread count from
  `getOption("nfhs5.threads", 4)`.
* In the NFHS-5 Stata files, the tagged missing value `.a` shows a missing
  answer to a question that applied. The value `.` shows a question that did
  not apply. `nfhs5_build()` keeps both as `NA` in the Parquet tables. By
  default (`tagged_na = "keep"`), it records each `.a` cell in
  `labels.duckdb`. `nfhs5_missing()` gives these cells.
* Indicator helpers for anemia, child anthropometry, child mortality,
  concentration indices, century-month dates and birth sequences.
* State and district maps with `nfhs5_attach_geometry()` and
  `nfhs5_plot_map()`.
* An aggregate-only MCP server, `nfhs5_mcp_server()`, for AI assistants.
* `nfhs5_attach_geometry(level = "district")` gives each of the seven
  pairs of districts with the same name (Hamirpur, Bilaspur, Pratapgarh,
  Balrampur, Aurangabad, Raigarh, Bijapur) its own `sdist`. The GeoJSON uses
  one code for each pair.
* New article "Temperature and Biomarkers" links each biomarker measurement
  to ERA5 and IMD weather for its district and day.
