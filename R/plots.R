coxcomb_levels <- c("CLAN", "Clan-Adhocracy", "ADHOCRACY", "Market-Adhocracy",
                    "MARKET", "Market-Hierarchy", "HIERARCHY", "Clan-Hierarchy",
                    "BALANCED")

coxcomb_shares <- function(subculture) {
  groups <- factor(subculture, levels = coxcomb_levels)
  if (!length(groups) || anyNA(groups)) {
    stop("Coxcomb diagrams require at least one classified response.", call. = FALSE)
  }
  percentages <- 100 * as.numeric(table(groups)) / length(groups)
  setNames(percentages, coxcomb_levels)
}

coxcomb_scale <- function(...) {
  shares <- unlist(list(...))
  maximum <- max(10, shares[names(shares) != "BALANCED"])
  min(100, max(pretty(c(0, maximum), n = 4)))
}

coxcomb_plot <- function(shares, sample_size, state, scale_max) {
  inner <- 0.30
  radius <- function(percent) sqrt(inner^2 + (1 - inner^2) * percent / scale_max)
  directions <- pi / 2 - (0:7) * pi / 4
  colors <- c("#28796F", "#46928D", "#4278AA", "#7767A4",
              "#AB5271", "#B66957", "#A87536", "#7D864A")
  labels <- data.frame(
    x = 1.28 * cos(directions),
    y = 1.28 * sin(directions),
    name = c("Clan", "Clan\u2013\nadhocracy", "Adhocracy", "Market\u2013\nadhocracy",
             "Market", "Market\u2013\nhierarchy", "Hierarchy", "Clan\u2013\nhierarchy"),
    percentage = sprintf("%.1f%%", shares[1:8]),
    color = colors
  )
  ring_steps <- pretty(c(0, scale_max), n = 4)
  ring_steps <- sort(unique(c(ring_steps[ring_steps > 0 & ring_steps < scale_max],
                             scale_max)))
  theta <- seq(0, 2 * pi, length.out = 241)
  rings <- bind_rows(lapply(c(0, ring_steps), function(percent) {
    tibble(percent = percent, x = radius(percent) * cos(theta),
           y = radius(percent) * sin(theta))
  }))
  # Equal angular widths make annular sector area proportional to percentage.
  slices <- bind_rows(lapply(which(shares[1:8] > 0), function(i) {
    arc <- seq(directions[i] - pi / 8, directions[i] + pi / 8, length.out = 65)
    outer <- radius(shares[i])
    tibble(group = i, x = c(outer * cos(arc), inner * cos(rev(arc))),
           y = c(outer * sin(arc), inner * sin(rev(arc))), color = colors[i])
  }))
  if (!nrow(slices)) {
    slices <- tibble(group = integer(), x = double(), y = double(), color = character())
  }
  boundaries <- directions + pi / 8
  spokes <- data.frame(x = inner * cos(boundaries), y = inner * sin(boundaries),
                       xend = cos(boundaries), yend = sin(boundaries))

  ggplot() +
    geom_segment(data = spokes, aes(x, y, xend = xend, yend = yend),
                 color = "#E0E7EB", linewidth = 0.35) +
    geom_path(data = rings, aes(x, y, group = percent),
              color = "#D5DFE5", linewidth = 0.38) +
    geom_polygon(data = slices, aes(x, y, group = group, fill = color),
                 color = "white", linewidth = 0.6) +
    geom_path(data = filter(rings, percent == 0), aes(x, y),
              color = "#CED9DF", linewidth = 0.45) +
    geom_text(data = labels, aes(x, y = y + 0.032, label = name),
              vjust = 0, lineheight = 0.9, fontface = "bold",
              color = "#172D3B", size = 4.1) +
    geom_text(data = labels, aes(x, y = y - 0.036, label = percentage, color = color),
              vjust = 1, fontface = "bold", size = 4.2) +
    annotate("text", x = 0, y = 0.065, label = "Balanced",
             color = "#435867", size = 3.8, fontface = "bold") +
    annotate("text", x = 0, y = -0.068, label = sprintf("%.1f%%", shares["BALANCED"]),
             color = "#172D3B", size = 6, fontface = "bold") +
    scale_fill_identity() +
    scale_color_identity() +
    coord_fixed(xlim = c(-1.60, 1.60), ylim = c(-1.51, 1.51), expand = FALSE) +
    labs(
      title = paste(state, "culture"),
      subtitle = sprintf("Subculture distribution  |  N = %s",
                         format(sample_size, big.mark = ",", scientific = FALSE, trim = TRUE)),
      caption = sprintf("Shares of all respondents. Sector area represents share. Outer ring = %g%%.",
                        scale_max)
    ) +
    theme_void(base_family = "sans") +
    theme(
      plot.background = element_rect(fill = "white", color = NA),
      plot.title = element_text(color = "#172D3B", face = "bold", size = 23, hjust = 0.5),
      plot.subtitle = element_text(color = "#435867", size = 11, hjust = 0.5,
                                   margin = margin(t = 5, b = 8)),
      plot.caption = element_text(color = "#435867", size = 9, hjust = 0.5,
                                  margin = margin(t = 8)),
      plot.margin = margin(24, 24, 20, 24)
    )
}

ocai_plots <- function(result) {
  assert_ocai_result(result)
  data <- result$respondents

  means <- result$profile
  orientation <- c(pi / 2, 0, -pi / 2, pi)
  profiles <- bind_rows(
    tibble(State = "NOW", score = means$Now_mean, angle = orientation),
    tibble(State = "PREFERRED", score = means$Preferred_mean, angle = orientation)
  ) %>% mutate(x = score * cos(angle), y = score * sin(angle))
  steps <- pretty(c(0, max(25, profiles$score)), n = 4)
  limit <- max(steps)
  rings <- bind_rows(lapply(steps[steps > 0], function(step) {
    tibble(step = step, x = step * cos(orientation), y = step * sin(orientation))
  }))
  radar_plot <- ggplot(profiles, aes(x, y, color = State)) +
    geom_polygon(data = rings, aes(x, y, group = step), inherit.aes = FALSE,
                 fill = NA, color = "#D5DFE5") +
    geom_hline(yintercept = 0, color = "#D5DFE5") +
    geom_vline(xintercept = 0, color = "#D5DFE5") +
    geom_polygon(aes(group = State), fill = NA, linewidth = 1) +
    geom_point(size = 2.5) +
    annotate("text", x = 1.15 * limit * cos(orientation),
             y = 1.15 * limit * sin(orientation), label = means$Dimension) +
    scale_color_manual(values = c(NOW = "#417A9D", PREFERRED = "#B23042")) +
    coord_fixed(xlim = c(-1.4, 1.4) * limit, ylim = c(-1.25, 1.25) * limit) +
    labs(title = "Organizational culture profile", caption = sprintf("Outer ring = %g points.", limit)) +
    theme_void() + theme(legend.position = "bottom", legend.title = element_blank())

  # Create scatter plot for NOW
  now_plot <- ggplot(data, aes(x = Nx, y = Ny)) +
    geom_abline(
      slope = 1,
      intercept = 0,
      linetype = "solid",
      color = "grey"
    ) +
    geom_abline(
      slope = -1,
      intercept = 0,
      linetype = "solid",
      color = "grey"
    ) +
    geom_abline(
      slope = 0,
      intercept = 0,
      linetype = "dashed",
      color = "grey"
    ) +
    geom_vline(xintercept = 0,
               linetype = "dashed",
               color = "grey") +
    annotate(
      "text",
      x = -34,
      y = 36,
      label = "Clan",
      color = "black",
      size = 5,
      fontface = "bold",
      angle = -45
    ) +
    annotate(
      "text",
      x = 36,
      y = -34,
      label = "Market",
      color = "black",
      size = 5,
      fontface = "bold",
      angle = -45
    ) +
    annotate(
      "text",
      x = 35,
      y = 37,
      label = "Adhocracy",
      color = "black",
      size = 5,
      fontface = "bold",
      angle = 45
    ) +
    annotate(
      "text",
      x = -35,
      y = -33,
      label = "Hierarchy",
      color = "black",
      size = 5,
      fontface = "bold",
      angle = 45
    ) +
    geom_point(color = "#669BBC",
               size = 3,
               alpha = 0.7) +  # Place points last to ensure they are on top
    theme_minimal() +
    labs(title = "Perceived Organisational Culture", x = "", y = "") +
    theme(
      text = element_text(size = 14),
      plot.title = element_text(size = 18, face = "bold", hjust = 0.5),
      # Formatting the title
      plot.margin = margin(
        t = 10,
        r = 10,
        b = 10,
        l = 10
      ),
      # Adjust margins
      panel.grid = element_blank()  # Remove grid lines
    ) +
    xlim(-55, 55) +
    ylim(-55, 55) +
    coord_fixed(ratio = 1)

  # Create scatter plot for PREF
  pref_plot <- ggplot(data, aes(x = Px, y = Py)) +
    geom_abline(
      slope = 1,
      intercept = 0,
      linetype = "solid",
      color = "grey"
    ) +
    geom_abline(
      slope = -1,
      intercept = 0,
      linetype = "solid",
      color = "grey"
    ) +
    geom_abline(
      slope = 0,
      intercept = 0,
      linetype = "dashed",
      color = "grey"
    ) +
    geom_vline(xintercept = 0,
               linetype = "dashed",
               color = "grey") +
    annotate(
      "text",
      x = -34,
      y = 36,
      label = "Clan",
      color = "black",
      size = 5,
      fontface = "bold",
      angle = -45
    ) +
    annotate(
      "text",
      x = 36,
      y = -34,
      label = "Market",
      color = "black",
      size = 5,
      fontface = "bold",
      angle = -45
    ) +
    annotate(
      "text",
      x = 35,
      y = 37,
      label = "Adhocracy",
      color = "black",
      size = 5,
      fontface = "bold",
      angle = 45
    ) +
    annotate(
      "text",
      x = -35,
      y = -33,
      label = "Hierarchy",
      color = "black",
      size = 5,
      fontface = "bold",
      angle = 45
    ) +
    geom_point(color = "#C1121F",
               size = 3,
               alpha = 0.7) +  # Place points last to ensure they are on top
    theme_minimal() +
    labs(title = "Preferred Organisational Culture", x = "", y = "") +
    theme(
      text = element_text(size = 14),
      plot.title = element_text(size = 18, face = "bold", hjust = 0.5),
      # Formatting the title
      plot.margin = margin(
        t = 20,
        r = 20,
        b = 20,
        l = 20
      ),
      # Adjust margins
      panel.grid = element_blank()  # Remove grid lines
    ) +
    xlim(-55, 55) +
    ylim(-55, 55) +
    coord_fixed(ratio = 1)

  # Calculate centroids
  centroid_now <- result$positions[1L, ] %>%
    transmute(X = Centroid_x, Y = Centroid_y, Category = "NOW")

  centroid_pref <- result$positions[2L, ] %>%
    transmute(X = Centroid_x, Y = Centroid_y, Category = "PREF")

  # Combine centroid data
  centroids <- bind_rows(centroid_now, centroid_pref)

  # Create a new dataset combining NOW and PREF data
  data_combined <- data %>%
    rename(
      NowX = Nx,
      NowY = Ny,
      PrefX = Px,
      PrefY = Py
    ) %>%
    pivot_longer(cols = c(NowX, PrefX),
                 names_to = "TypeX",
                 values_to = "X") %>%
    pivot_longer(cols = c(NowY, PrefY),
                 names_to = "TypeY",
                 values_to = "Y") %>%
    filter(substr(TypeX, 1, 3) == substr(TypeY, 1, 3)) %>%  # Ensure we match NowX with NowY, PrefX with PrefY
    mutate(Category = ifelse(substr(TypeX, 1, 3) == "Now", "NOW", "PREF"))
  # Plot both NOW and PREF values in one graph with centroids and arrow
  combined_plot <- ggplot(data_combined, aes(x = X, y = Y, color = Category)) +
    # Add quadrant lines
    geom_abline(
      slope = 1,
      intercept = 0,
      linetype = "solid",
      color = "black"
    ) +
    geom_abline(
      slope = -1,
      intercept = 0,
      linetype = "solid",
      color = "black"
    ) +
    geom_abline(
      slope = 0,
      intercept = 0,
      linetype = "dashed",
      color = "black"
    ) +
    geom_vline(xintercept = 0,
               linetype = "dashed",
               color = "black") +
    # Add quadrant labels
    annotate(
      "text",
      x = -34,
      y = 36,
      label = "Clan",
      color = "black",
      size = 5,
      fontface = "bold",
      angle = -45
    ) +
    annotate(
      "text",
      x = 36,
      y = -34,
      label = "Market",
      color = "black",
      size = 5,
      fontface = "bold",
      angle = -45
    ) +
    annotate(
      "text",
      x = 35,
      y = 37,
      label = "Adhocracy",
      color = "black",
      size = 5,
      fontface = "bold",
      angle = 45
    ) +
    annotate(
      "text",
      x = -35,
      y = -33,
      label = "Hierarchy",
      color = "black",
      size = 5,
      fontface = "bold",
      angle = 45
    ) +
    # Scatter plot of points (NOW and PREF)
    geom_point(size = 3, alpha = 0.7) +
    # Centroid points with black stroke and fill based on Category
    geom_point(
      data = centroids,
      aes(x = X, y = Y, fill = Category),
      size = 5,
      shape = 23,
      color = "black",
      stroke = 1.5
    ) +
    # Arrow from NOW to PREF centroid
    geom_segment(
      data = centroid_now,
      aes(
        x = X,
        y = Y,
        xend = centroid_pref$X,
        yend = centroid_pref$Y
      ),
      arrow = arrow(length = grid::unit(0.1, "inches"), type = "closed"),
      color = "black",
      linewidth = 1
    ) +
    # Define colors for NOW and PREF
    scale_color_manual(values = c("NOW" = "#669BBC", "PREF" = "#C1121F")) +
    scale_fill_manual(values = c("NOW" = "#669BBC", "PREF" = "#C1121F")) +  # Fill for centroids
    # Theme and Labels
    theme_minimal() +
    labs(
      title = "Perceived vs Preferred Organisational Culture",
      x = "",
      y = "",
      color = "Legend",
      fill = "Legend"
    ) +
    theme(
      text = element_text(size = 14),
      plot.title = element_text(size = 18, face = "bold", hjust = 0.5),
      # Formatting the title
      plot.margin = margin(
        t = 20,
        r = 20,
        b = 20,
        l = 20
      ),
      # Adjust margins
      panel.grid = element_blank(),
      # Remove grid lines
      legend.position = "bottom"  # Move legend to bottom
    ) +
    # Axis limits
    xlim(-55, 55) +
    ylim(-55, 55) +
    coord_fixed(ratio = 1)

  now_shares <- coxcomb_shares(data$NOW_subc)
  pref_shares <- coxcomb_shares(data$PREF_subc)
  shared_coxcomb_scale <- coxcomb_scale(now_shares, pref_shares)
  coxcomb_plots <- list(
    NOW = coxcomb_plot(now_shares, nrow(data), "Perceived", shared_coxcomb_scale),
    PREF = coxcomb_plot(pref_shares, nrow(data), "Preferred", shared_coxcomb_scale)
  )


  subc_levels <- c(
    "CLAN",
    "Clan-Adhocracy",
    "ADHOCRACY",
    "Market-Adhocracy",
    "MARKET",
    "Market-Hierarchy",
    "HIERARCHY",
    "Clan-Hierarchy"
  )

  centroid_pairs <- result$subcultures %>%
    filter(PREF_subc %in% subc_levels) %>%
    transmute(PREF_subc, Px = mean_Px, Py = mean_Py, Nx = mean_Nx, Ny = mean_Ny, n, H)
  pref_centroids <- select(centroid_pairs, PREF_subc, Px, Py, n, H)

  balanced_n <- data %>%
    filter(PREF_subc == "BALANCED") %>%
    summarise(n = n()) %>%
    pull(n)

  balanced_point <- tibble(
    PREF_subc = "BALANCED",
    Px = 0,
    Py = 0,
    n  = balanced_n,
    H  = NA_real_
  )

  pref_points <- bind_rows(pref_centroids, filter(balanced_point, n > 0)) %>%
    mutate(type = if_else(PREF_subc == "BALANCED", "Balanced", "Subculture"))

  # Keep the CVF frame proportional to the observed centroids.
  extent <- max(24, 1.32 * max(abs(c(centroid_pairs$Px, centroid_pairs$Py,
                                     centroid_pairs$Nx, centroid_pairs$Ny, 0))))
  pref_subculture_plot <- ggplot() +
    annotate(
      "rect",
      xmin = 0,
      xmax = extent,
      ymin = 0,
      ymax = extent,
      fill = "#C6DBEF",
      alpha = 0.06,
      color = NA
    ) +
    annotate(
      "rect",
      xmin = -extent,
      xmax = 0,
      ymin = 0,
      ymax = extent,
      fill = "#C7E9C0",
      alpha = 0.06,
      color = NA
    ) +
    annotate(
      "rect",
      xmin = 0,
      xmax = extent,
      ymin = -extent,
      ymax = 0,
      fill = "#FDD0A2",
      alpha = 0.06,
      color = NA
    ) +
    annotate(
      "rect",
      xmin = -extent,
      xmax = 0,
      ymin = -extent,
      ymax = 0,
      fill = "#D9D9D9",
      alpha = 0.06,
      color = NA
    ) +

    geom_abline(
      slope = 1,
      intercept = 0,
      linetype = "solid",
      color = "grey70"
    ) +
    geom_abline(
      slope = -1,
      intercept = 0,
      linetype = "solid",
      color = "grey70"
    ) +
    geom_hline(yintercept = 0,
               linetype = "dashed",
               color = "grey80") +
    geom_vline(xintercept = 0,
               linetype = "dashed",
               color = "grey80") +

    annotate(
      "text",
      x = -0.75 * extent,
      y = 0.75 * extent,
      label = "Clan",
      color = "grey20",
      size = 5,
      fontface = "bold",
      angle = -45
    ) +
    annotate(
      "text",
      x = 0.75 * extent,
      y = -0.75 * extent,
      label = "Market",
      color = "grey20",
      size = 5,
      fontface = "bold",
      angle = -45
    ) +
    annotate(
      "text",
      x = 0.75 * extent,
      y = 0.75 * extent,
      label = "Adhocracy",
      color = "grey20",
      size = 5,
      fontface = "bold",
      angle =  45
    ) +
    annotate(
      "text",
      x = -0.75 * extent,
      y = -0.75 * extent,
      label = "Hierarchy",
      color = "grey20",
      size = 5,
      fontface = "bold",
      angle =  45
    ) +

    geom_segment(
      data = centroid_pairs,
      aes(
        x = Nx,
        y = Ny,
        xend = Px,
        yend = Py
      ),
      color = "grey40",
      arrow = grid::arrow(length = grid::unit(2, "mm")),
      linewidth = 0.9,
      alpha = 0.9
    ) +

    geom_point(
      data = centroid_pairs,
      aes(x = Nx, y = Ny),
      shape = 16,
      size = 2.6,
      color = "black",
      alpha = 0.85
    ) +

    geom_point(
      data = pref_points %>% filter(PREF_subc != "BALANCED"),
      aes(
        x = Px,
        y = Py,
        size = n,
        fill = H
      ),
      shape = 21,
      color = "black",
      alpha = 0.85,
      stroke = 0.6
    ) +
    geom_point(
      data = pref_points %>% filter(PREF_subc == "BALANCED"),
      aes(x = Px, y = Py, size = n),
      shape = 21,
      fill = "white",
      color = "black",
      alpha = 0.85,
      stroke = 0.6
    ) +
    scale_size_area(max_size = 18, guide = "none") +
    scale_fill_gradient(
      low = "#d74e59",
      high = "#F7D6D9",
      na.value = "white",
      guide = "none"
    ) +

    geom_point(
      data = pref_centroids,
      aes(x = Px, y = Py),
      shape = 16,
      size = 2.2,
      color = "black"
    ) +

    ggrepel::geom_label_repel(
      data = pref_points,
      aes(x = Px, y = Py, label = PREF_subc),
      seed = 12,
      max.overlaps = Inf,
      box.padding = 0.45,
      point.padding = 0.55,
      min.segment.length = 0,
      segment.color = "#566977",
      fill = "white",
      size = 3.1,
      fontface = "bold",
      color = "#333333"
    ) +

    theme_minimal() +
    theme(
      panel.background = element_rect(fill = "#f8f9fa", color = NA),
      plot.background  = element_rect(fill = "white", color = NA),
      text             = element_text(color = "#333333", size = 14),
      plot.title       = element_text(size = 18, face = "bold", hjust = 0.5),
      panel.grid       = element_blank(),
      legend.position  = "none",
      plot.margin      = margin(20, 20, 20, 20)
    ) +
    labs(title = "Preferred Subculture Centroids in CVF Space", x = NULL, y = NULL) +
    coord_fixed(xlim = c(-extent, extent), ylim = c(-extent, extent))

  list(Radar_Plot = radar_plot, Scatter_Now = now_plot, Scatter_Pref = pref_plot,
       Combined_Plot = combined_plot, NOW_subc_Coxcomb = coxcomb_plots$NOW,
       PREF_subc_Coxcomb = coxcomb_plots$PREF,
       PREF_subculture_centroids_circle_with_NOW_and_links_Hcolor = pref_subculture_plot)
}
