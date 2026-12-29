library(CVFcentroid)

profiles <- data.frame(
  ID = 1:8,
  An = c(25, 40, 60, 10, 24, 21, 19, 14),
  Bn = c(25, 20, 15, 20, rep(25, 4)),
  Cn = c(25, 20, 10, 50, rep(25, 4)),
  Dn = c(25, 20, 15, 20, rep(25, 4)),
  Ap = c(25, 45, 50, 20, rep(25, 4)),
  Bp = c(25, 25, 25, 30, rep(25, 4)),
  Cp = c(25, 15, 10, 30, rep(25, 4)),
  Dp = c(25, 15, 15, 20, rep(25, 4))
)

checked <- ocai_validate(profiles)
stopifnot(
  identical(checked$audit$Status[checked$audit$State == "NOW"],
            c(rep("exact", 4), "accepted", "rescaled", "review", "excluded")),
  identical(checked$data$ID, 1:6),
  sum(unlist(checked$data[5, 2:5])) == 99,
  isTRUE(all.equal(sum(unlist(checked$data[6, 2:5])), 100))
)

result <- ocai_analyze(profiles)
historical <- ocai_analyze(profiles, preferred_reference = "now")
r_now <- result$individual_profile$NOW_Length
r_pref <- result$individual_profile$PREFERRED_Length
stopifnot(
  nrow(result$individual_profile) == 6L,
  identical(result$individual_profile$NOW_Subculture[1], "BALANCED"),
  is.na(result$individual_profile$NP_Direction[1]),
  isTRUE(all.equal(result$positions$Balanced_threshold[2], sd(r_pref) / mean(r_pref))),
  isTRUE(all.equal(historical$positions$Balanced_threshold[2], sd(r_pref) / mean(r_now)))
)
stopifnot(length(ocai_plots(result)) == 7L, length(ocai_tables(result)) == 8L)
balanced <- ocai_analyze(profiles[1, ])
stopifnot(balanced$respondents$PREF_subc == "BALANCED",
          balanced$change$M == 0,
          length(ocai_plots(balanced)) == 7L)

counts <- result$subcultures
stopifnot(
  all(counts$n == counts$n_dom + counts$n_slight + counts$n_balanced),
  counts$n_balanced[counts$PREF_subc == "BALANCED"] ==
    sum(result$respondents$PREF_subc == "BALANCED"),
  balanced$subcultures$n_balanced == 1L,
  counts$n_dom[counts$PREF_subc == "BALANCED"] == 0L,
  is.na(result$respondents$pref_d_s[1])
)

export_dir <- tempfile("cvfcentroid-export-")
ocai_export(result, export_dir, figures = FALSE, tables = FALSE)
citation_file <- file.path(export_dir, "please cite me.txt")
stopifnot(file.exists(citation_file), any(grepl("10.1057/s41599-025-05819-3",
          readLines(citation_file), fixed = TRUE)))
