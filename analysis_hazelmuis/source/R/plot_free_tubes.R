#' Plot the proportion of available (unoccupied) nesting tubes per transect
#'
#' Creates a faceted dot-and-line overview showing the percentage of available
#' nesting tubes per transect across years and survey periods, after excluding
#' tubes occupied by non-target species according to the specified criterion.
#'
#' @param df_occupancy A data frame containing cleaned tube-level occupancy
#'   records (e.g., `nestbuizen_occupancy`), including columns `jaar`,
#'   `cluster`, `locatie`, `sublocatie`, `periode`, and `datum`.
#' @param df_occupied A data frame specifying tube-visits occupied by other
#'   species to exclude via `anti_join()`, containing columns `locatie`,
#'   `sublocatie`, `jaar`, and `periode`.
#' @param df_max_tubes A data frame with expected total tubes per transect,
#'   containing `locatie` and `totaal_nestbuizen`. Defaults to
#'   `max_buizen_per_locatie`.
#' @param title_text A character string used as the plot title.
#'
#' @return A [ggplot2::ggplot] object showing the proportion of free nesting
#'   tubes per transect, survey period, year, and forest cluster.

plot_free_tubes <- function(
  df_occupancy,
  df_occupied,
  df_max_tubes,
  title_text
) {
  pct_breaks <- seq(10, 100, by = 10)
  pct_labels <- paste(pct_breaks, "%")
  legend_colors <- c(
    "cornflowerblue",
    viridis::viridis(9, option = "inferno", direction = 1)
  )
  
  df_occupancy %>%
    # Filter out visits outside target inspection windows
    filter(periode != "Buiten periode") %>%
    # Filter out tubes occupied by other species (criterion-specific)
    anti_join(
      df_occupied,
      by = join_by(locatie, sublocatie, jaar, periode)
    ) %>%
    group_by(jaar, cluster, locatie, periode) %>%
    summarise(
      n_bezoeken_num      = n_distinct(datum),
      n_nestbuizen_geteld = n_distinct(sublocatie),
      n                   = n_distinct(datum, sublocatie),
      .groups             = "drop"
    ) %>%
    
    # Fill in missing combinations of transects and survey windows
    complete(
      nesting(cluster, locatie),
      nesting(jaar, periode),
      fill = list(
        n_bezoeken_num      = 0,
        n_nestbuizen_geteld = 0,
        n                   = 0
      )
    ) %>%
    
    # Join expected total tubes per transect
    left_join(df_max_tubes, by = "locatie") %>%
    
    # Compute completion rate and visit flags
    mutate(
      is_nul       = n_bezoeken_num == 0,
      pct_compleet = (n / totaal_nestbuizen) * 100,
      is_honderd   = pct_compleet == 100,
      ratio        = n / totaal_nestbuizen,
      periode      = str_remove(periode, "^T"),
      locatie      = paste0(locatie, " (N = ", totaal_nestbuizen, ")")
    ) %>%
    
    # Visualization
    ggplot(aes(x = periode, y = locatie)) +
    
    # Line connecting surveyed periods per transect
    geom_line(data = . %>% filter(!is_nul), aes(group = locatie), color = "grey60") +
    
    # Points for surveyed periods (scaled and colored by completeness)
    geom_point(
      data  = . %>% filter(!is_nul),
      aes(colour = pct_compleet, size = pct_compleet),
      shape = 16
    ) +
    
    # Red cross for unvisited transects (0% surveyed or 0% free tubes)
    geom_point(
      data        = . %>% filter(is_nul),
      shape       = 4,
      size        = 3,
      stroke      = 1.2,
      color       = "red",
      show.legend = FALSE
    ) +
    
    # Continuous size scale across 10% steps
    scale_size_continuous(
      range  = c(1, 5),
      limits = c(0, 100),
      breaks = pct_breaks,
      labels = pct_labels
    ) +
    
    # Gradient color scale matching exact same breaks/labels
    scale_colour_gradientn(
      colours = rev(legend_colors),
      limits  = c(0, 100),
      breaks  = pct_breaks,
      labels  = pct_labels
    ) +
    
    # Reverse legend order so 100% appears at the top
    guides(
      colour = guide_legend(reverse = TRUE),
      size   = guide_legend(reverse = TRUE)
    ) +
    
    # Matching titles ensure ggplot merges size and color into one legend
    labs(
      title  = title_text,
      x      = "Telperiode",
      y      = "Transect",
      colour = "Proportie vrije\nnestbuizen",
      size   = "Proportie vrije\nnestbuizen"
    ) +
    facet_grid(cluster ~ jaar, scales = "free_y") +
    theme_minimal()
}
