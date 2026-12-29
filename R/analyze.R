classify_ocai <- function(angle, radius, threshold) {
  groups <- rep(NA_character_, length(angle))
  for (i in seq_along(ocai_pure_axes)) {
    delta <- abs(ang_diff(angle, ocai_pure_axes[[i]]))
    groups[delta <= 30 + 1e-10] <- names(ocai_pure_axes)[i]
  }
  blended <- is.na(groups)
  names_blended <- c("Clan-Adhocracy", "Clan-Hierarchy", "Market-Hierarchy",
                     "Market-Adhocracy")
  groups[blended] <- names_blended[1L + floor(angle[blended] / 90)]
  groups[radius == 0 | radius < threshold] <- "BALANCED"
  groups
}

ocai_pure_axes <- c(ADHOCRACY = 0, CLAN = 90, HIERARCHY = 180, MARKET = 270)

balance_threshold <- function(radius, reference) {
  if (length(radius) < 2L || reference == 0) return(0)
  stats::sd(radius) / reference
}

ocai_strength <- function(subculture, radius, mean_radius) {
  strength <- ifelse(radius < mean_radius, "(slight)", "(dominant)")
  strength[subculture == "BALANCED"] <- NA_character_
  strength
}

profile_angle <- function(angle, length) ifelse(length == 0, NA_real_, angle)

# Signed shortest angular difference in degrees.
ang_diff <- function(theta, axis) (theta - axis + 180) %% 360 - 180

calc_H_group <- function(theta, subculture) {
  axes <- c(ocai_pure_axes, "Clan-Adhocracy" = 45, "Clan-Hierarchy" = 135,
            "Market-Hierarchy" = 225, "Market-Adhocracy" = 315)
  axis <- unname(axes[subculture])
  if (is.na(axis)) return(NA_real_)
  width <- if (subculture %in% names(ocai_pure_axes)) 60 else 30
  sd(ang_diff(theta, axis)) / width
}

profile_test <- function(x, reference = 0) {
  if (length(x) < 2L) return(rep(NA_real_, 3L))
  test <- tryCatch(stats::t.test(x, mu = reference), error = function(e) NULL)
  if (is.null(test)) return(rep(NA_real_, 3L))
  c(unname(test$conf.int), test$p.value)
}

ocai_analyze <- function(data, accept_pct = 1, rescale_pct = 5,
                         preferred_reference = c("preferred", "now")) {
  preferred_reference <- match.arg(preferred_reference)
  checked <- ocai_validate(data, accept_pct, rescale_pct)
  data <- checked$data
  if (!nrow(data)) {
    stop("No eligible respondents. Call ocai_validate() to inspect the audit.", call. = FALSE)
  }

  data$Nx <- (data$Bn - data$Dn) / 2
  data$Ny <- (data$An - data$Cn) / 2

  # Calculate PREF coordinates
  data$Px <- (data$Bp - data$Dp) / 2
  data$Py <- (data$Ap - data$Cp) / 2

  data$Now_Distance <- sqrt(data$Nx^2 + data$Ny^2)
  data$Pref_Distance <- sqrt(data$Px^2 + data$Py^2)
  ## Calculate Compass Tangent (Bearing in Degrees)
  data$Now_Angle <- (atan2(data$Ny, data$Nx) * 180 / pi) %% 360
  data$Pref_Angle <- (atan2(data$Py, data$Px) * 180 / pi) %% 360

  DistancemeanNOW <- mean(data$Now_Distance)
  DistancemeanPREF <- mean(data$Pref_Distance)
  RelativeSDNOW <- balance_threshold(data$Now_Distance, DistancemeanNOW)
  ref <- if (preferred_reference == "now") DistancemeanNOW else DistancemeanPREF
  RelativeSDPREF <- balance_threshold(data$Pref_Distance, ref)
  data$NOW_subc <- classify_ocai(data$Now_Angle, data$Now_Distance, RelativeSDNOW)
  data$PREF_subc <- classify_ocai(data$Pref_Angle, data$Pref_Distance, RelativeSDPREF)
  data$now_d_s <- ocai_strength(data$NOW_subc, data$Now_Distance, DistancemeanNOW)
  data$pref_d_s <- ocai_strength(data$PREF_subc, data$Pref_Distance, DistancemeanPREF)
  data$NP_shift <- sqrt((data$Px - data$Nx)^2 + (data$Py - data$Ny)^2)

  # Individual areas (orthogonal quadrilateral) - NOW and PREF
  data <- data %>%
    mutate(
      # NOW
      Area_N = ((An + Cn) * (Bn + Dn)) / 2,
      DBI_N  = ((An + Cn) * (Bn + Dn)) / 2500,

      # PREF
      Area_P = ((Ap + Cp) * (Bp + Dp)) / 2,
      DBI_P  = ((Ap + Cp) * (Bp + Dp)) / 2500
    )

  dx <- data$Px - data$Nx
  dy <- data$Py - data$Ny
  np_angle <- (atan2(dy, dx) * 180 / pi) %% 360
  diagonal <- dx != 0 & dy != 0
  np_angle[diagonal] <- (atan(dx[diagonal] / dy[diagonal]) * 180 / pi +
                          180 * (dx[diagonal] < 0)) %% 360

  individual_profile <- data.frame(
    data[c("ID", "An", "Bn", "Cn", "Dn", "Ap", "Bp", "Cp", "Dp")],
    NOW_Length = data$Now_Distance,
    PREFERRED_Length = data$Pref_Distance,
    NOW_Angle = profile_angle(data$Now_Angle, data$Now_Distance),
    PREFERRED_Angle = profile_angle(data$Pref_Angle, data$Pref_Distance),
    NOW_Subculture = data$NOW_subc,
    PREFERRED_Subculture = data$PREF_subc,
    NP_Legacy_Angle = profile_angle(np_angle, data$NP_shift),
    NP_Length = data$NP_shift,
    NP_Direction = profile_angle((atan2(dy, dx) * 180 / pi) %% 360, data$NP_shift)
  )

  valid_pref <- data %>%
    filter(!is.na(PREF_subc), PREF_subc != "", PREF_subc != "missing")

  denom_n <- nrow(valid_pref)

  subculture_table_pref <- valid_pref %>%
    group_by(PREF_subc) %>%
    summarise(
      n_dom    = sum(pref_d_s == "(dominant)", na.rm = TRUE),
      n_slight = sum(pref_d_s == "(slight)", na.rm = TRUE),
      n_balanced = sum(PREF_subc == "BALANCED"),
      n        = n(),
      `n%`     = 100 * n / denom_n,

      mean_len_NP_shift = mean(NP_shift, na.rm = TRUE),

      Pref_Clan      = mean(Ap, na.rm = TRUE),
      Pref_Adhocracy = mean(Bp, na.rm = TRUE),
      Pref_Market    = mean(Cp, na.rm = TRUE),
      Pref_Hierarchy = mean(Dp, na.rm = TRUE),

      Now_Clan      = mean(An, na.rm = TRUE),
      Now_Adhocracy = mean(Bn, na.rm = TRUE),
      Now_Market    = mean(Cn, na.rm = TRUE),
      Now_Hierarchy = mean(Dn, na.rm = TRUE),

      mean_Px = mean(Px, na.rm = TRUE),
      mean_Py = mean(Py, na.rm = TRUE),
      mean_Nx = mean(Nx, na.rm = TRUE),
      mean_Ny = mean(Ny, na.rm = TRUE),

      H = calc_H_group(Pref_Angle, first(PREF_subc)),

      mean_DBI_P  = mean(DBI_P, na.rm = TRUE),
      sd_DBI_P    = sd(DBI_P, na.rm = TRUE),
      mean_Area_P = mean(Area_P, na.rm = TRUE),
      sd_Area_P   = sd(Area_P, na.rm = TRUE),

      .groups = "drop"
    ) %>%
    arrange(desc(n))

  subculture_table_pref <- subculture_table_pref %>%
    mutate(N_len = sqrt(mean_Nx^2 + mean_Ny^2),
           P_len = sqrt(mean_Px^2 + mean_Py^2))

  profile_results <- bind_rows(lapply(seq_along(LETTERS[1:4]), function(i) {
    now <- data[[paste0(LETTERS[i], "n")]]
    preferred <- data[[paste0(LETTERS[i], "p")]]
    paired <- profile_test(preferred - now)
    versus_25 <- profile_test(preferred, 25)
    tibble(Dimension = c("Clan", "Adhocracy", "Market", "Hierarchy")[i],
           N = length(now), Now_mean = mean(now), Now_SD = sd(now),
           Preferred_mean = mean(preferred), Preferred_SD = sd(preferred),
           Difference = mean(preferred - now), CI_low = paired[1],
           CI_high = paired[2], P_paired = paired[3], P_vs_25 = versus_25[3])
  })) %>%
    mutate(P_paired_Holm = p.adjust(P_paired, method = "holm"),
           P_vs_25_Holm = p.adjust(P_vs_25, method = "holm"))

  position_statistics <- function(state, x, y, radius, threshold) {
    x_bar <- mean(x)
    y_bar <- mean(y)
    r_bar <- sqrt(x_bar^2 + y_bar^2)
    tibble(State = state, N = length(x), Centroid_x = x_bar, Centroid_y = y_bar,
           Centroid_length = r_bar,
           Centroid_angle = profile_angle((atan2(y_bar, x_bar) * 180 / pi) %% 360, r_bar),
           Mean_radius = mean(radius), Radius_SD = sd(radius),
           Balanced_threshold = threshold,
           Mean_centroid_distance = mean(sqrt((x - x_bar)^2 + (y - y_bar)^2)))
  }

  position_results <- bind_rows(
    position_statistics("NOW", data$Nx, data$Ny, data$Now_Distance, RelativeSDNOW),
    position_statistics("PREFERRED", data$Px, data$Py, data$Pref_Distance, RelativeSDPREF)
  )
  dx_mean <- mean(dx)
  dy_mean <- mean(dy)
  net_length <- sqrt(dx_mean^2 + dy_mean^2)
  shift_results <- tibble(
    N = length(dx), Change_x = dx_mean, Change_y = dy_mean,
    Centroid_shift = net_length,
    Direction = profile_angle((atan2(dy_mean, dx_mean) * 180 / pi) %% 360, net_length),
    Mean_individual_shift = mean(data$NP_shift),
    Individual_shift_SD = sd(data$NP_shift),
    M = sum(subculture_table_pref$mean_len_NP_shift),
    M_rounded_groups = sum(round(subculture_table_pref$mean_len_NP_shift, 2))
  )
  composition_results <- bind_rows(
    tibble(State = "NOW", Subculture = data$NOW_subc),
    tibble(State = "PREFERRED", Subculture = data$PREF_subc)
  ) %>%
    count(State, Subculture, name = "N") %>%
    group_by(State) %>%
    mutate(Percent = 100 * N / sum(N)) %>%
    ungroup()

  structure(list(
    respondents = data, validation = checked$audit, individual_profile = individual_profile,
    subcultures = subculture_table_pref, composition = composition_results,
    profile = profile_results, positions = position_results, change = shift_results,
    preferred_reference = preferred_reference
  ), class = "ocai_analysis")
}
