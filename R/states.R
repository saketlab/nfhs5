# v024 codes with the canonical spellings of bharatversh and the regions of the NFHS-5 report
.NFHS5_STATES <- data.frame(
  code = c(1:25, 27:37),
  name = c(
    "Jammu & Kashmir", "Himachal Pradesh", "Punjab", "Chandigarh", "Uttarakhand", "Haryana",
    "Delhi", "Rajasthan", "Uttar Pradesh", "Bihar", "Sikkim", "Arunachal Pradesh", "Nagaland",
    "Manipur", "Mizoram", "Tripura", "Meghalaya", "Assam", "West Bengal", "Jharkhand", "Odisha",
    "Chhattisgarh", "Madhya Pradesh", "Gujarat", "Dadra & Nagar Haveli & Daman & Diu",
    "Maharashtra", "Andhra Pradesh", "Karnataka", "Goa", "Lakshadweep", "Kerala", "Tamil Nadu",
    "Puducherry", "Andaman & Nicobar Islands", "Telangana", "Ladakh"
  ),
  region = c(
    "North", "North", "North", "North", "North", "North", "North", "North", "Central", "East",
    "Northeast", "Northeast", "Northeast", "Northeast", "Northeast", "Northeast", "Northeast",
    "Northeast", "East", "East", "East", "Central", "Central", "West", "West", "West", "South",
    "South", "West", "South", "South", "South", "South", "South", "South", "North"
  ),
  stringsAsFactors = FALSE
)

.NFHS5_STATE_ALIASES <- c(
  "india" = "India", "nct of delhi" = "Delhi", "nct delhi" = "Delhi", "new delhi" = "Delhi",
  "orissa" = "Odisha", "pondicherry" = "Puducherry", "uttaranchal" = "Uttarakhand",
  "a and n islands" = "Andaman & Nicobar Islands", "andaman and nicobar" = "Andaman & Nicobar Islands"
)

# Agencies use "&" and "and" as the same word
.nfhs5_state_key <- function(x) trimws(gsub("[^a-z0-9]+", " ", gsub("&", "and", tolower(x), fixed = TRUE)))


#' Harmonized state and union territory names
#'
#' Converts NFHS-5 state codes (`v024`, `hv024`, `mv024`) or other forms of
#' state names ("nct of delhi", "Orissa", "Dadra & Nagar Haveli and Daman &
#' Diu") to the canonical names that all indiastack packages use. Then you
#' can join results across surveys. [nfhs5_decode()] applies this function to
#' state columns automatically.
#'
#' @param x State codes (numeric) or names (character).
#' @return Character vector with the same length as `x`. The function keeps
#'   unknown names as they are, and gives a warning.
#' @export
#' @seealso [nfhs5_region()]
#'
#' @examples
#' nfhs5_state_label(c(7, 25))
#' nfhs5_state_label(c("nct of delhi", "Orissa"))
nfhs5_state_label <- function(x) {
  if (is.numeric(x)) {
    return(.NFHS5_STATES$name[match(x, .NFHS5_STATES$code)])
  }
  keys <- .nfhs5_state_key(x)
  out <- .NFHS5_STATES$name[match(keys, .nfhs5_state_key(.NFHS5_STATES$name))]
  alias <- unname(.NFHS5_STATE_ALIASES[match(keys, names(.NFHS5_STATE_ALIASES))])
  out <- ifelse(is.na(out), alias, out)
  missing <- is.na(out) & !is.na(x)
  if (any(missing)) {
    cli::cli_warn("Cannot harmonize state name{?s} {.val {unique(x[missing])}}. The output keeps the original text.")
    out[missing] <- x[missing]
  }
  out
}


#' NFHS-5 region of a state
#'
#' Puts the 36 states and union territories into the six regions of the
#' NFHS-5 national report: North, Central, East, Northeast, West and
#' South.
#'
#' @param v024 State code (`v024`, `hv024` or `mv024`).
#' @return A factor with levels in that order. Unknown codes give `NA`.
#' @export
#' @seealso [nfhs5_state_label()]
#'
#' @examples
#' nfhs5_region(c(7, 10, 32))
nfhs5_region <- function(v024) {
  factor(.NFHS5_STATES$region[match(v024, .NFHS5_STATES$code)],
    levels = c("North", "Central", "East", "Northeast", "West", "South")
  )
}
