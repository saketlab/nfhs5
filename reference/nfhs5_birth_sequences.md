# Tabulate child gender sequences by parity

Reads each mother's birth history, sorts by `bord` (birth order), and
builds a gender string per mother: `"M"` for male, `"F"` for female.
`"MMF"` means two boys followed by a girl. Counts sequences within
parity groups, optionally by state or district.

## Usage

``` r
nfhs5_birth_sequences(con, by = NULL, max_parity = 8L)
```

## Arguments

- con:

  Connection from
  [`nfhs5_connect()`](https://saketkc.github.io/nfhs5/reference/nfhs5_connect.md).

- by:

  `NULL` (national), `"state"`, or `"district"`. Use
  [`nfhs5_decode()`](https://saketkc.github.io/nfhs5/reference/nfhs5_decode.md)
  after the call to add label columns.

- max_parity:

  Drop sequences longer than this. Default `8`. Set to `Inf` to keep
  all.

## Value

Tibble with columns `parity`, `sequence`, `n` (plus `v024`/`sdist` when
`by` is set). Sorted by parity, then descending count.

## Examples

``` r
if (FALSE) { # \dontrun{
# National gender sequences - all parities
nfhs5_birth_sequences(con)

# Parity-2 only: MM vs MF vs FM vs FF
nfhs5_birth_sequences(con) |>
  dplyr::filter(parity == 2)

# State breakdown for parity 1 and 2
nfhs5_birth_sequences(con, by = "state") |>
  dplyr::filter(parity <= 2) |>
  nfhs5_decode(con, v024, table = "individual")
} # }
```
