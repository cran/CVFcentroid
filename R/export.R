assert_ocai_result <- function(result) {
  if (!inherits(result, "ocai_analysis")) {
    stop("result must come from ocai_analyze().", call. = FALSE)
  }
}

ocai_export <- function(result, directory, figures = TRUE, tables = TRUE) {
  assert_ocai_result(result)
  if (!dir.exists(directory) && !dir.create(directory, recursive = TRUE)) {
    stop("Could not create the output directory.", call. = FALSE)
  }

  citation_source <- system.file("please-cite-me.txt", package = "CVFcentroid",
                                 mustWork = TRUE)
  citation_file <- file.path(directory, "please cite me.txt")
  if (!file.copy(citation_source, citation_file, overwrite = TRUE)) {
    stop("Could not write the citation file: ", citation_file, call. = FALSE)
  }

  utils::write.csv(result$validation, file.path(directory, "OCAI_validation.csv"),
                   row.names = FALSE, na = "")
  utils::write.csv(result$individual_profile, file.path(directory, "OCAI_SPSS_profile.csv"),
                   row.names = FALSE, na = "")
  writexl::write_xlsx(list(output = result$individual_profile, validation = result$validation),
                      file.path(directory, "OCAI_SPSS_profile.xlsx"))
  writexl::write_xlsx(result$respondents, file.path(directory, "OCAI_individual_results.xlsx"))
  writexl::write_xlsx(result$subcultures, file.path(directory, "Subculture_summary_PREF.xlsx"))

  if (tables) {
    pub_dir <- file.path(directory, "pub_tables")
    dir.create(pub_dir, showWarnings = FALSE)
    formatted <- ocai_tables(result)
    for (name in names(formatted)) {
      gt::gtsave(formatted[[name]], filename = paste0(name, ".html"), path = pub_dir)
    }
    subculture_table_pref <- result$subcultures
    tab1_counts <- subculture_table_pref %>%
      select(PREF_subc, n_dom, n_slight, n_balanced, n, `n%`)

    tab2_means_abcd <- subculture_table_pref %>%
      select(
        PREF_subc,
        Pref_Clan,
        Pref_Adhocracy,
        Pref_Market,
        Pref_Hierarchy,
        Now_Clan,
        Now_Adhocracy,
        Now_Market,
        Now_Hierarchy
      )

    tab3_coords <- subculture_table_pref %>%
      select(PREF_subc,
             mean_Px,
             mean_Py,
             mean_Nx,
             mean_Ny,
             N_len,
             P_len,
             mean_len_NP_shift)

    tab4_h_dbi <- subculture_table_pref %>%
      select(PREF_subc, H, mean_DBI_P, sd_DBI_P, mean_Area_P, sd_Area_P)
    writexl::write_xlsx(list(
      Full_summary = result$subcultures, Table1_counts = tab1_counts,
      Table2_ABCD_means = tab2_means_abcd, Table3_coordinates = tab3_coords,
      Table4_H_DBI_Area = tab4_h_dbi, Table5_Organization_profile = result$profile,
      Table6_Centroids_dispersion = result$positions, Table7_Culture_change = result$change,
      Table8_Composition = result$composition
    ), file.path(directory, "Subculture_tables_PUBLICATION.xlsx"))
  }
  if (figures) {
    plots <- ocai_plots(result)
    for (name in names(plots)) {
      size <- if (grepl("Coxcomb", name, fixed = TRUE)) 8 else 7
      for (extension in c("png", "svg")) {
        ggsave(file.path(directory, paste0(name, ".", extension)), plots[[name]],
               width = size, height = size, dpi = 300, bg = "white",
               device = if (extension == "svg") svglite::svglite else "png")
      }
    }
  }
  invisible(normalizePath(directory))
}
