# w is the weight for India. ws is the weight for states and districts. d005 and sdweight differ in more than scale.
.nfhs5_fs_recode <- function(design, table, file, ...) {
  d <- .NFHS5_DESIGN[[design]]
  r <- c(
    table = table, w = d[["weight"]], ws = d[["sweight"]], st = d[["state"]], dist = d[["dist"]],
    res = d[["res"]], phase = d[["phase"]], file = file
  )
  o <- c(...)
  r[names(o)] <- o
  r
}

.NFHS5_FS_RECODES <- list(
  pr = .nfhs5_fs_recode("household", "household_member", "household members"),
  prm = .nfhs5_fs_recode("household", "household_member", "household members (men's subsample)",
    w = "hv028", ws = "shmweight"
  ),
  hr = .nfhs5_fs_recode("household", "household", "households"),
  ir = .nfhs5_fs_recode("individual", "individual", "women's interviews"),
  dv = .nfhs5_fs_recode("individual", "individual", "women's interviews (domestic violence module)",
    w = "d005", ws = "sdweight"
  ),
  mr = .nfhs5_fs_recode("men", "men", "men's interviews"),
  kr = .nfhs5_fs_recode("individual", "children", "births in the last 5 years"),
  # each measured man with a link to his interview, for the men's weights. .nfhs5_fs_source() makes this table.
  menb = .nfhs5_fs_recode("household", "men_measured", "men measured in the household, linked to their interview",
    w = "mv005", ws = "smweight"
  ),
  # one row for each reported death. .nfhs5_fs_source() makes this table.
  death = .nfhs5_fs_recode("household", "deaths", "deaths reported by households")
)

.fsi <- function(id, recode, value, pop = TRUE, type = "pct", phase1 = NULL) {
  list(
    id = id, recode = recode, value = rlang::enexpr(value), pop = rlang::enexpr(pop),
    type = type, phase1 = rlang::enexpr(phase1)
  )
}

.NFHS5_FS_SCALE <- c(ratio1000 = 1000, pct = 100, mean = 1)

# sex ratio: females divided by males. Other types: a share of the population.
.nfhs5_fs_num_den <- function(v, w, type) {
  den <- if (type == "ratio1000") rlang::expr(!!w * (1 - !!v)) else w
  list(
    num = rlang::expr(sum(ifelse(is.na(!!v) | is.na(!!w), 0, !!w * !!v), na.rm = TRUE)),
    den = rlang::expr(sum(ifelse(is.na(!!v) | is.na(!!w), 0, !!den), na.rm = TRUE))
  )
}

# indicator definitions. For the comparison with the published fact sheets, refer to vignette("reproducing-factsheets").
.nfhs5_fs_defs <- function() {
  vax <- function(x) rlang::expr(!!rlang::sym(x) %in% 1:4)
  yes <- function(x) rlang::expr(!is.na(!!rlang::sym(x)) & !!rlang::sym(x) == 1)
  no <- function(x) rlang::expr(!is.na(!!rlang::sym(x)) & !!rlang::sym(x) == 0)
  dj <- quote(hv102 == 1)
  df <- quote(hv103 == 1)
  cmw <- quote(v502 == 1)
  c1223 <- quote(b5 == 1 & b19 >= 12 & b19 <= 23)
  u5 <- quote(b5 == 1 & b19 < 60)
  bmi_w <- quote(v445 >= 1200 & v445 < 6000 & v213 != 1 & (is.na(v222) | v222 >= 2))
  # hv105 98 is age not known
  glu <- quote(hv105 >= 15 & hv105 != 98 & shb74 >= 20 & shb74 < 500)
  # mean of measurements 2 and 3. If not valid, mean of 1 and 2, or the one valid measurement. Values of 990 or more are not measurements.
  okbp <- function(x) rlang::expr((!is.na(!!rlang::sym(x)) & !!rlang::sym(x) >= 20 & !!rlang::sym(x) < 990))
  bpread <- function(k) {
    r <- rlang::syms(paste0(c("shb18", "shb25", "shb29"), k))
    o <- lapply(paste0(c("shb18", "shb25", "shb29"), k), okbp)
    rlang::expr(ifelse(!!o[[2]] & !!o[[3]], (!!r[[2]] + !!r[[3]]) / 2,
      ifelse(!!o[[1]] & !!o[[2]], (!!r[[1]] + !!r[[2]]) / 2,
        ifelse(!!o[[2]], !!r[[2]], ifelse(!!o[[1]], !!r[[1]], NA))
      )
    ))
  }
  sys <- rlang::call2("(", bpread("s"))
  dia <- rlang::call2("(", bpread("d"))
  bp <- rlang::expr(hv105 >= 15 & hv105 != 98 & !is.na(!!sys) & !is.na(!!dia))
  mild <- rlang::expr(((!!sys >= 140 & !!sys < 160) | (!!dia >= 90 & !!dia < 100)) & !(!!sys >= 160 | !!dia >= 100))
  severe <- rlang::expr((!!sys >= 160 | !!dia >= 100))
  tt_n <- quote(ifelse(m1 > 0 & m1 < 8, m1, 0) + ifelse(!is.na(m1a) & m1a > 0 & m1a < 8, m1a, 0))
  # years from the last injection before this pregnancy to the birth (DHS RH_ANC.do)
  tt_y <- quote(ifelse(m1 >= 1 & m1 < 8, 0, ifelse(!is.na(m1d) & m1d < 20, m1d - floor(b19 / 12), 9999)))
  ari <- quote(h31b == 1 & h31c %in% c(1, 3))
  hiv_w <- rlang::expr(!!yes("v754cp") & !!yes("v754dp") & !!yes("v756") & !!no("v754jp") & !!no("v754wp"))
  hiv_m <- rlang::expr(!!yes("mv754cp") & !!yes("mv754dp") & !!yes("mv756") & !!no("mv754jp") & !!no("mv754wp"))
  dv_base <- quote(v044 == 1 & v502 > 0 & v012 >= 18)
  # vaccine status codes 1-4: date on card, mother's report, marked on card, identified
  dose <- function(x) rlang::expr(as.integer(!is.na(!!rlang::sym(x)) & !!rlang::sym(x) %in% 1:4))
  doses <- function(xs) Reduce(function(a, b) rlang::expr(!!a + !!b), lapply(xs, dose))
  card <- function(x) rlang::expr(as.integer(!is.na(!!rlang::sym(x)) & !!rlang::sym(x) %in% c(1, 3, 4)))
  cards <- function(xs) Reduce(function(a, b) rlang::expr(!!a + !!b), lapply(xs, card))
  dpt3 <- rlang::expr((!!doses(c("h3", "h5", "h7")) >= 3 | !!doses(c("h51", "h52", "h53")) >= 3))
  full <- rlang::expr(!!dose("h2") == 1 & !!dose("h9") == 1 & !!doses(c("h4", "h6", "h8")) >= 3 & !!dpt3)
  full_card <- rlang::expr(!!card("h2") == 1 & !!card("h9") == 1 & !!cards(c("h4", "h6", "h8")) >= 3 &
    (!!cards(c("h3", "h5", "h7")) >= 3 | !!cards(c("h51", "h52", "h53")) >= 3))
  # use an explicit ( call. dbplyr does not put brackets around a spliced |, and rlang removes literal parentheses around !!.
  anyyes <- function(xs) rlang::call2("(", Reduce(function(a, b) rlang::expr(!!a | !!b), lapply(xs, yes)))
  # facility or provider only. Pharmacy, shop, relative, healer, camp and anganwadi do not count.
  care_d <- anyyes(paste0("h12", c(letters[1:10], "l", "m", "n", "r", "u")))
  care_f <- anyyes(paste0("h32", c(letters[1:10], "l", "m", "n", "r", "v")))
  within2d <- function(t) rlang::expr(((!!t >= 100 & !!t <= 147) | (!!t >= 200 & !!t <= 202)))
  vita_card <- quote((!is.na(h33y) & !is.na(h33m) & h33y > 1900 & h33y < 9997 & h33m >= 1 & h33m <= 12 &
    (v007 * 12 + v006) - (h33y * 12 + h33m) < 6))
  youngest <- quote(bidx == 1 & b5 == 1 & b9 == 0)
  g <- function(xs) rlang::expr(as.integer(!!anyyes(xs)))
  grp_grain <- g(c("v412a", "v414e", "v414f"))
  grp_other <- rlang::expr(!!g("v414o") + !!g(c("v414a", "v414m", "v414n", "v414t")) + !!g("v414g") +
    !!g(c("v414i", "v414j", "v414k")) + !!g("v414l"))
  groups7 <- rlang::expr(!!grp_grain + !!grp_other + !!g(c("v411", "v411a", "v414p", "v414v")))
  groups6 <- rlang::expr(!!grp_grain + !!grp_other)
  feeds <- quote(ifelse(is.na(m39) | m39 > 7, 0, m39))
  milk <- quote(ifelse(is.na(v469e) | v469e > 7, 0, v469e) + ifelse(is.na(v469f) | v469f > 7, 0, v469f) +
    ifelse(is.na(v469x) | v469x > 7, 0, v469x))
  diet_bf <- rlang::expr((m4 == 95 & !!groups7 >= 4 & ((b19 <= 8 & !!feeds >= 2) | (b19 >= 9 & !!feeds >= 3))))
  diet_nbf <- rlang::expr((m4 != 95 & !!milk >= 2 & !!groups6 >= 4 & !!feeds + !!milk >= 4))
  given <- anyyes(c(
    "v409", "v410", "v411", "v411a", "v412a", "v412b", "v412c", "v413", "v414a", "v414e", "v414f",
    "v414g", "v414i", "v414j", "v414k", "v414l", "v414m", "v414n", "v414o", "v414p", "v414s", "v414t", "v414v", "m39a"
  ))
  solid <- anyyes(c(
    "m39a", "v412a", "v414e", "v414f", "v414o", "v414a", "v414m", "v414n", "v414t", "v414g",
    "v414i", "v414j", "v414k", "v414l", "v414p", "v414s"
  ))
  oop <- quote(ifelse(s451 < 99998, s451, 0) + ifelse(s452a < 99998, s452a, 0) + ifelse(s452b < 99998, s452b, 0) +
    ifelse(s452c < 99998, s452c, 0) + ifelse(s452d < 99998, s452d, 0))
  oop_dk <- quote((s451 >= 99998 | s452a >= 99998 | s452b >= 99998 | s452c >= 99998 | s452d >= 99998))

  defs <- list(
    .fsi(1, "pr", hv106 %in% 1:3, !!df & hv104 == 2 & hv105 >= 6 & hv105 < 98),
    .fsi(2, "pr", hv105 < 15, !!df),
    .fsi(3, "pr", hv104 == 2, !!df & hv104 %in% 1:2, type = "ratio1000"),
    .fsi(5, "pr", hv140 %in% 1:2, !!dj & hv105 < 5),
    .fsi(7, "pr", hv206 == 1, !!dj),
    .fsi(8, "pr", hv201 %in% c(11, 12, 13, 14, 21, 31, 41, 51, 61, 62, 71, 92), !!dj),
    .fsi(9, "pr", hv205 %in% c(11, 12, 13, 15, 21, 22, 41) & hv225 == 0, !!dj),
    .fsi(10, "hr", hv226 %in% 1:4),
    .fsi(11, "hr", hv234a == 1, hv234a %in% 0:1),
    .fsi(14, "ir", v155 %in% 1:2, phase1 = v106 >= 2 | v155 %in% 1:2),
    .fsi(15, "mr", mv155 %in% 1:2, mv012 < 50, phase1 = mv106 >= 2 | mv155 %in% 1:2),
    .fsi(16, "ir", v133 >= 10 & v133 < 98),
    .fsi(17, "mr", mv133 >= 10 & mv133 < 98, mv012 < 50),
    .fsi(18, "ir", v171a %in% 1:3),
    .fsi(19, "mr", mv171a %in% 1:3, mv012 < 50),
    .fsi(20, "ir", !is.na(s308c) & s308c - v011 < 216, v012 >= 20 & v012 <= 24),
    .fsi(21, "mr", !is.na(sm223c) & sm223c - mv011 < 252, mv012 >= 25 & mv012 <= 29),
    .fsi(23, "ir", v201 > 0 | v213 == 1, v012 <= 19),
    .fsi(28, "ir", v313 > 0, !!cmw),
    .fsi(29, "ir", v313 == 3, !!cmw),
    .fsi(30, "ir", v312 == 6, !!cmw),
    .fsi(31, "ir", v312 == 7, !!cmw),
    .fsi(32, "ir", v312 == 2, !!cmw),
    .fsi(33, "ir", v312 == 1, !!cmw),
    .fsi(34, "ir", v312 == 5, !!cmw),
    .fsi(35, "ir", v312 == 3, !!cmw),
    .fsi(36, "ir", v626a %in% 1:2, !!cmw),
    .fsi(37, "ir", v626a == 1, !!cmw),
    .fsi(40, "kr", !is.na(m13) & m13 < 4, bidx == 1),
    .fsi(41, "kr", !is.na(m14) & m14 >= 4 & m14 < 98, bidx == 1),
    .fsi(42, "kr", (m1 >= 2 & m1 < 8) | (!!tt_n >= 2 & !!tt_y <= 2) | (!!tt_n >= 3 & !!tt_y <= 4) |
      (!!tt_n >= 4 & !!tt_y <= 9) | !!tt_n >= 5, bidx == 1),
    .fsi(43, "kr", !is.na(m46) & m46 >= 100 & m46 < 998, bidx == 1),
    .fsi(44, "kr", !is.na(m46) & m46 >= 180 & m46 < 998, bidx == 1),
    .fsi(45, "kr", s413 == 1, bidx == 1 & s410 == 1),
    .fsi(50, "kr", m15 >= 20 & m15 <= 33),
    .fsi(51, "kr", m15 >= 20 & m15 <= 27),
    .fsi(52, "kr", m15 >= 10 & m15 <= 13 & (m3a == 1 | m3b == 1 | m3c == 1)),
    .fsi(53, "kr", m3a == 1 | m3b == 1 | m3c == 1),
    .fsi(54, "kr", m17 == 1),
    .fsi(55, "kr", m17 == 1, m15 >= 30 & m15 <= 33),
    .fsi(56, "kr", m17 == 1, m15 >= 20 & m15 <= 27),
    .fsi(57, "kr", !!full, !!c1223),
    .fsi(59, "kr", !!vax("h2"), !!c1223),
    .fsi(60, "kr", !!vax("h4") & !!vax("h6") & !!vax("h8"), !!c1223),
    .fsi(61, "kr", !!dpt3, !!c1223),
    .fsi(62, "kr", !!vax("h9"), !!c1223),
    .fsi(68, "kr", s515 >= 41 & s515 <= 52, !!c1223 & !is.na(s515)),
    .fsi(69, "kr", h11 %in% 1:2, !!u5),
    .fsi(70, "kr", h13 %in% 1:2, !!u5 & h11 %in% 1:2),
    .fsi(71, "kr", h15e == 1, !!u5 & h11 %in% 1:2),
    .fsi(73, "kr", !!ari, !!u5),
    .fsi(74, "kr", !!care_f, !!u5 & (h22 == 1 | !!ari)),
    .fsi(81, "pr", hc70 < -200, !!df & hc70 < 9996),
    .fsi(82, "pr", hc72 < -200, !!df & hc72 < 9996),
    .fsi(83, "pr", hc72 < -300, !!df & hc72 < 9996),
    .fsi(84, "pr", hc71 < -200, !!df & hc71 < 9996),
    .fsi(85, "pr", hc72 > 200, !!df & hc72 < 9996),
    .fsi(86, "ir", v445 < 1850, !!bmi_w),
    .fsi(87, "menb", hb40 < 1850, !!df & hv104 == 1 & mv012 <= 49 & hb40 >= 1200 & hb40 < 6000),
    .fsi(88, "ir", v445 >= 2500, !!bmi_w),
    .fsi(89, "menb", hb40 >= 2500, !!df & hv104 == 1 & mv012 <= 49 & hb40 >= 1200 & hb40 < 6000),
    # remove verbal-only consent (hc52 7). Children with the code "refused" had a test, and they count.
    .fsi(92, "pr", hc57 %in% 1:3, !!df & hc1 >= 6 & hc1 <= 59 & hc57 %in% 1:4 & hc52 %in% c(1, 2)),
    .fsi(93, "ir", v457 %in% 1:3, v457 %in% 1:4 & v213 != 1),
    .fsi(94, "ir", v457 %in% 1:3, v457 %in% 1:4 & v213 == 1),
    .fsi(95, "ir", v457 %in% 1:3, v457 %in% 1:4),
    .fsi(96, "ir", v457 %in% 1:3, v457 %in% 1:4 & v012 <= 19),
    .fsi(97, "menb", hb57 %in% 1:3, !!df & hv104 == 1 & hv105 >= 15 & hv105 <= 49 & hb57 %in% 1:4),
    .fsi(99, "pr", shb74 > 140 & shb74 <= 160, hv104 == 2 & !!glu),
    .fsi(100, "pr", shb74 > 160, hv104 == 2 & !!glu),
    .fsi(101, "pr", shb74 > 140 | shb57 == 1, hv104 == 2 & !!glu),
    .fsi(102, "pr", shb74 > 140 & shb74 <= 160, hv104 == 1 & !!glu),
    .fsi(103, "pr", shb74 > 160, hv104 == 1 & !!glu),
    .fsi(104, "pr", shb74 > 140 | shb57 == 1, hv104 == 1 & !!glu),
    .fsi(105, "pr", !!mild, hv104 == 2 & !!bp),
    .fsi(106, "pr", !!severe, hv104 == 2 & !!bp),
    .fsi(107, "pr", !!sys >= 140 | !!dia >= 90 | !!yes("shb21"), hv104 == 2 & !!bp),
    .fsi(108, "pr", !!mild, hv104 == 1 & !!bp),
    .fsi(109, "pr", !!severe, hv104 == 1 & !!bp),
    .fsi(110, "pr", !!sys >= 140 | !!dia >= 90 | !!yes("shb21"), hv104 == 1 & !!bp),
    # cancer screening comes from the interviews. "Not asked" counts as "not screened".
    .fsi(111, "ir", !!yes("sb79"), v012 >= 30),
    .fsi(112, "ir", !!yes("sb80"), v012 >= 30),
    .fsi(113, "ir", !!yes("sb81"), v012 >= 30),
    .fsi(114, "mr", !!yes("smb81"), mv012 >= 30 & mv012 <= 49),
    .fsi(115, "ir", !!hiv_w, !is.na(v751)),
    .fsi(116, "mr", !!hiv_m, mv012 < 50 & !is.na(mv751)),
    .fsi(117, "ir", !!yes("v754cp"), !is.na(v751)),
    .fsi(118, "mr", !!yes("mv754cp"), mv012 < 50 & !is.na(mv751)),
    .fsi(119, "ir", v743a %in% 1:2 | v743b %in% 1:2 | v743d %in% 1:2, !!cmw & !is.na(v743a)),
    .fsi(120, "ir", v731 %in% 1:3 & v741 %in% 1:2),
    .fsi(121, "ir", v745a %in% 1:3 | v745b %in% 1:3, !is.na(v745a)),
    .fsi(122, "ir", s931 == 1, !is.na(s931)),
    .fsi(123, "ir", s932 == 1, !is.na(s932)),
    # the phase-1 fact sheets did not count menstrual cups
    .fsi(124, "ir", !!anyyes(c("s260b", "s260c", "s260d", "s260e")), v012 <= 24,
      phase1 = !!anyyes(c("s260b", "s260c", "s260d"))
    ),
    # includes a previous husband
    .fsi(125, "dv", d106 == 1 | d107 == 1 | d108 == 1 | (!is.na(d130a) & d130a %in% 1:4) |
      (!is.na(d130b) & d130b %in% 1:4), !!dv_base),
    .fsi(126, "dv", d118y == 0, !!dv_base & (v201 > 0 | v213 == 1 | v228 == 1)),
    .fsi(4, "kr", b4 == 2, TRUE, type = "ratio1000"),
    .fsi(6, "death", reg == 1, dcmc >= hv008 - 36 & dcmc <= hv008 - 1),
    .fsi(12, "hr", sh71 == 1),
    .fsi(13, "pr", hv121 %in% 1:2 & hv123 == 0, !!df & hv105 - floor((hv008 - 1432) / 12) == 5),
    .fsi(38, "ir", !!yes("s356"), v313 != 3),
    # users who started their method in the last 5 years (fact sheet footnote 8)
    .fsi(39, "ir", !!yes("v3a02") | !!yes("v3a03"), v312 %in% c(1, 2, 3, 6) & v008 - v317 < 60),
    .fsi(46, "kr", (!!yes("m62") & !!within2d(quote(m63)) & m64 %in% 11:13) |
      (!!yes("m66") & !!within2d(quote(m67)) & m68 %in% 11:13), bidx == 1),
    .fsi(47, "kr", !!oop, bidx == 1 & m15 >= 20 & m15 <= 27 & !is.na(s451) & !(!!oop_dk), type = "mean"),
    .fsi(
      48, "kr", !!yes("m70") & ((m71 >= 100 & m71 <= 124) | m71 %in% c(200, 201)) & m73 >= 20 & m73 <= 33,
      bidx == 1 & m15 >= 11 & m15 <= 13
    ),
    .fsi(49, "kr", (!!yes("m74") & !!within2d(quote(m75)) & m76 %in% 11:13) |
      (!!yes("m70") & !!within2d(quote(m71)) & m72 %in% 11:13), bidx == 1),
    .fsi(58, "kr", !!full_card, !!c1223 & h1 == 1),
    .fsi(63, "kr", !!dose("h9") == 1 & !!dose("h9a") == 1, b5 == 1 & b19 >= 24 & b19 <= 35),
    .fsi(64, "kr", !!doses(c("h57", "h58", "h59")) >= 3, !!c1223),
    .fsi(65, "kr", !!doses(c("h51", "h52", "h53")) >= 3 | !!doses(c("h61", "h62", "h63")) >= 3, !!c1223),
    .fsi(66, "kr", !!yes("h34") | !!vita_card, b5 == 1 & b19 >= 9 & b19 <= 59 & !is.na(h34)),
    .fsi(67, "kr", s515 >= 11 & s515 <= 28, !!c1223 & !is.na(s515)),
    .fsi(72, "kr", !!care_d, !!u5 & h11 %in% 1:2),
    .fsi(75, "kr", !is.na(m34) & m34 >= 0 & m34 <= 100, bidx == 1 & b19 < 36),
    .fsi(76, "kr", m4 == 95 & !(!!given), !!youngest & b19 < 6),
    .fsi(77, "kr", m4 == 95 & !!solid, !!youngest & b19 >= 6 & b19 <= 8),
    .fsi(78, "kr", !!diet_bf, !!youngest & b19 >= 6 & b19 <= 23 & m4 == 95),
    .fsi(79, "kr", !!diet_nbf, !!youngest & b19 >= 6 & b19 <= 23 & m4 != 95),
    .fsi(80, "kr", !!diet_bf | !!diet_nbf, !!youngest & b19 >= 6 & b19 <= 23),
    # 999.5/999.6 mean not measured
    .fsi(90, "ir", s305 / s306 >= 0.85, s305 > 0 & s306 > 0 & s305 < 999 & s306 < 999 & v213 != 1),
    .fsi(91, "mr", smb305 / smb306 >= 0.90, mv012 <= 49 & smb305 > 0 & smb306 > 0 & smb305 < 999 & smb306 < 999),
    .fsi(98, "menb", hb57 %in% 1:3, !!df & hv104 == 1 & mv012 <= 19 & hb57 %in% 1:4),
    .fsi(127, "dv", !is.na(d126) & d126 < 18, v044 == 1 & v012 >= 18 & v012 <= 29),
    .fsi(128, "pr", sh25 == 1, hv104 == 2 & hv105 >= 15 & hv105 != 98 & !is.na(sh25)),
    .fsi(129, "pr", sh25 == 1, hv104 == 1 & hv105 >= 15 & hv105 != 98 & !is.na(sh25)),
    .fsi(130, "pr", sh26 == 1, hv104 == 2 & hv105 >= 15 & hv105 != 98 & !is.na(sh26)),
    .fsi(131, "pr", sh26 == 1, hv104 == 1 & hv105 >= 15 & hv105 != 98 & !is.na(sh26))
  )
  names(defs) <- vapply(defs, function(d) as.character(d$id), character(1))
  # named intermediate quantities. nfhs5_explain() shows them by name.
  derived <- list(
    systolic_bp = list(expr = sys, desc = "mean of the 2nd and 3rd systolic measurements (else the 1st and 2nd, else the one valid measurement)"),
    diastolic_bp = list(expr = dia, desc = "mean of the 2nd and 3rd diastolic measurements (else the 1st and 2nd, else the one valid measurement)"),
    delivery_cost = list(expr = oop, desc = "transport + hospital stay + tests + medicines + other (s451, s452a-d)"),
    tetanus_doses = list(expr = tt_n, desc = "tetanus injections during this pregnancy (m1) plus before it (m1a)"),
    years_since_tetanus = list(expr = tt_y, desc = "0 if the injection was during this pregnancy, else years from the last injection (m1d) to the birth"),
    solid_feeds = list(expr = feeds, desc = "number of solid or semi-solid food feeds yesterday (m39)"),
    milk_feeds = list(expr = milk, desc = "milk feeds yesterday: tinned or powdered milk, other milk, yogurt (v469e, v469f, v469x)"),
    food_groups = list(expr = groups7, desc = "food groups eaten yesterday, of 7: grains, legumes and nuts, dairy, flesh foods, eggs, vitamin A-rich and other fruit and vegetables"),
    food_groups_6 = list(expr = groups6, desc = "food groups eaten yesterday, of the 6 other than dairy"),
    given_other_than_breastmilk = list(expr = given, desc = "any liquid or food other than breast milk yesterday (v409-v414v, m39a)"),
    given_solid_food = list(expr = solid, desc = "any solid, semi-solid or soft food yesterday"),
    care_for_diarrhoea = list(expr = care_d, desc = "advice or treatment from a health facility or provider (h12a-n, r, u). Pharmacy, shop, traditional healer, camps and anganwadi centers do not count."),
    care_for_fever_ari = list(expr = care_f, desc = "advice or treatment from a health facility or provider (h32a-n, r, v). Pharmacy, shop and traditional healer do not count."),
    vitamin_a_on_card = list(expr = vita_card, desc = "a vitamin A date on the card, less than 6 months before the interview"),
    penta_or_dpt_3 = list(expr = dpt3, desc = "3 doses of DPT (h3, h5, h7) or of pentavalent vaccine (h51-h53)"),
    cost_dont_know = list(expr = oop_dk, desc = "any delivery cost item with the answer \"don't know\"")
  )
  attr(defs, "derived") <- derived
  defs
}

# survey variables referenced inside the quoted indicator definitions
utils::globalVariables(unique(unlist(lapply(.nfhs5_fs_defs(), function(d) c(all.vars(d$value), all.vars(d$pop), all.vars(d$phase1))))))
