fmt_pct <- function(x)
  sprintf("%.1f%%", x)

base_gt_style <- function(gt_tbl) {
  gt_tbl %>%
    tab_options(
      table.font.size = 12,
      heading.title.font.size = 14,
      heading.subtitle.font.size = 12,
      data_row.padding = px(3),
      table.border.top.style = "solid",
      table.border.bottom.style = "solid"
    ) %>%
    opt_table_outline() %>%
    opt_row_striping()
}

ocai_tables <- function(result) {
  assert_ocai_result(result)
  subculture_table_pref <- result$subcultures
  profile_results <- result$profile
  position_results <- result$positions
  shift_results <- result$change
  composition_results <- result$composition

  tab1_counts <- subculture_table_pref %>%
    select(PREF_subc, n_dom, n_slight, n_balanced, n, `n%`) %>%
    gt(rowname_col = "PREF_subc") %>%
    tab_header(title = "Subculture composition (PREF-based)", subtitle = "Dominant, slight, and Balanced counts and respondent shares") %>%
    fmt_number(columns = c(n_dom, n_slight, n_balanced, n), decimals = 0) %>%
    fmt_number(columns = c(`n%`), decimals = 1) %>%
    cols_label(
      n_dom = "Dominant",
      n_slight = "Slight",
      n_balanced = "Balanced",
      n = "Total",
      `n%` = "Share (%)"
    ) %>%
    base_gt_style()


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
    ) %>%
    gt(rowname_col = "PREF_subc") %>%
    tab_header(title = "Subculture means of OCAI dimensions", subtitle = "Preferred vs perceived (NOW) averages") %>%
    fmt_number(columns = everything(), decimals = 1) %>%
    tab_spanner(
      label = "Preferred (PREF)",
      columns = c(Pref_Clan, Pref_Adhocracy, Pref_Market, Pref_Hierarchy)
    ) %>%
    tab_spanner(
      label = "Perceived (NOW)",
      columns = c(Now_Clan, Now_Adhocracy, Now_Market, Now_Hierarchy)
    ) %>%
    cols_label(
      Pref_Clan = "Clan",
      Pref_Adhocracy = "Adhocracy",
      Pref_Market = "Market",
      Pref_Hierarchy = "Hierarchy",
      Now_Clan  = "Clan",
      Now_Adhocracy  = "Adhocracy",
      Now_Market  = "Market",
      Now_Hierarchy  = "Hierarchy"
    ) %>%
    base_gt_style()


  tab3_coords <- subculture_table_pref %>%
    select(PREF_subc,
           mean_Px,
           mean_Py,
           mean_Nx,
           mean_Ny,
           N_len,
           P_len,
           mean_len_NP_shift) %>%
    gt(rowname_col = "PREF_subc") %>%
    tab_header(title = "Subculture coordinates and vector lengths", subtitle = "Mean SDM coordinates (PREF & NOW), distances from origin, and mean N\u2192P shift") %>%
    fmt_number(
      columns = c(
        mean_Px,
        mean_Py,
        mean_Nx,
        mean_Ny,
        N_len,
        P_len,
        mean_len_NP_shift
      ),
      decimals = 2
    ) %>%
    tab_spanner(label = "Mean PREF point", columns = c(mean_Px, mean_Py)) %>%
    tab_spanner(label = "Mean NOW point", columns = c(mean_Nx, mean_Ny)) %>%
    cols_label(
      mean_Px = "Px",
      mean_Py = "Py",
      mean_Nx = "Nx",
      mean_Ny = "Ny",
      N_len = "N_len",
      P_len = "P_len",
      mean_len_NP_shift = "mean_len_NP_shift"
    ) %>%
    base_gt_style()


  tab4_h_dbi <- subculture_table_pref %>%
    select(PREF_subc, H, mean_DBI_P, sd_DBI_P, mean_Area_P, sd_Area_P) %>%
    gt(rowname_col = "PREF_subc") %>%
    tab_header(title = "Subculture homogeneity and structural balance", subtitle = "H index, DBI, and orthogonal area summaries (PREF)") %>%
    fmt_number(columns = c(H, mean_DBI_P, sd_DBI_P),
               decimals = 3) %>%
    fmt_number(columns = c(mean_Area_P, sd_Area_P),
               decimals = 1) %>%
    cols_label(
      H = "H",
      mean_DBI_P = "mean_DBI_P",
      sd_DBI_P = "sd_DBI_P",
      mean_Area_P = "mean_Area_P",
      sd_Area_P = "sd_Area_P"
    ) %>%
    base_gt_style()


  publication_table <- function(data, title, labels, note, decimals = 2,
                                probability = character()) {
    data %>%
      gt() %>%
      tab_header(title = title) %>%
      cols_label(.list = labels) %>%
      fmt_number(columns = where(is.numeric) & !any_of(c("N", probability)),
                 decimals = decimals) %>%
      fmt(columns = any_of(probability),
          fns = function(x) ifelse(is.na(x), NA_character_,
                                   ifelse(x < 0.001, "&lt;0.001", sprintf("%.3f", x)))) %>%
      sub_missing(missing_text = "\u2014") %>%
      tab_source_note(note) %>%
      base_gt_style()
  }

  tab5 <- publication_table(
    select(profile_results, -P_paired, -P_vs_25),
    "Organizational culture profile",
    list(Now_mean = "NOW mean", Now_SD = "NOW SD",
         Preferred_mean = "PREFERRED mean", Preferred_SD = "PREFERRED SD",
         Difference = "PREFERRED \u2212 NOW", CI_low = "95% CI lower", CI_high = "95% CI upper",
         P_paired_Holm = "Paired p", P_vs_25_Holm = "PREFERRED vs 25 p"),
    "Two-sided t-tests; Holm adjustment across four dimensions for each family. Confidence intervals are unadjusted.",
    probability = c("P_paired_Holm", "P_vs_25_Holm")
  )

  tab6 <- publication_table(
    position_results, "Centroids and dispersion",
    list(Centroid_x = "Centroid x", Centroid_y = "Centroid y",
         Centroid_length = "Centroid radius", Centroid_angle = "Centroid angle (\u00b0)",
         Mean_radius = "Mean radius", Radius_SD = "Radius SD",
         Balanced_threshold = "Balanced threshold", Mean_centroid_distance = "Mean distance to centroid"),
    "Centroid direction is counterclockwise from the positive x-axis. Mean radius describes individual position vectors."
  )

  tab7 <- publication_table(
    shift_results, "Change from perceived to preferred culture",
    list(Change_x = "Change in x", Change_y = "Change in y", Centroid_shift = "Centroid shift",
         Direction = "Direction (\u00b0)", Mean_individual_shift = "Mean individual shift",
         Individual_shift_SD = "Individual shift SD"),
    "M sums the mean individual shift lengths across the observed PREFERRED subcultures."
  )

  tab8 <- publication_table(
    composition_results, "Subculture composition by state",
    list(Percent = "Share (%)"), "Shares use the number of included respondents in each state."
  )

  list(Table1_counts = tab1_counts,
       Table2_ABCD_means = tab2_means_abcd,
       Table3_coordinates = tab3_coords,
       Table4_H_DBI_Area = tab4_h_dbi,
       Table5_organizational_profile = tab5,
       Table6_centroids_and_dispersion = tab6,
       Table7_culture_change = tab7,
       Table8_subculture_composition = tab8)
}
