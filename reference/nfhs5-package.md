# nfhs5: Query NFHS-5 microdata via DuckDB and Parquet

Provides a lightweight interface to NFHS-5 unit-level microdata.

**Typical workflow:**

    # 1. One-time: convert DTA files to Parquet + labels.duckdb
    nfhs5_build(
      dta_root   = "/path/to/NFHS5",   # contains Births/, Individual/, etc.
      output_dir = "~/data/nfhs5"
    )

    # 2. Every session: connect
    con <- nfhs5_connect("~/data/nfhs5")

    # 3. Query lazily with dplyr
    library(dplyr)
    nfhs5_table(con, "individual") |>
      filter(v025 == 1) |>           # urban
      select(caseid, v024, v106, v190) |>
      collect()

    # 4. Look up variable meanings
    nfhs5_search_vars(con, "wealth")
    nfhs5_var_label(con, "v190")
    nfhs5_val_labels(con, "v190", as_vector = TRUE)

    # 5. Decode coded columns after collect()
    df |> nfhs5_decode(con, v190, table = "individual")

    # 6. Disconnect
    nfhs5_disconnect(con)

## See also

Useful links:

- <https://saketkc.github.io/nfhs5/>

- <https://github.com/saketkc/nfhs5>

- Report bugs at <https://github.com/saketkc/nfhs5/issues>

## Author

**Maintainer**: Saket Choudhary <saketkc@gmail.com>

Authors:

- Saket Choudhary <saketkc@gmail.com>
