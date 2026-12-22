##
## Runs the Lesser Kestrel (Falco naumanni) PBR threshold review for BSH &
## DGY and returns every object the report template
## (report/pbr_lesser_kestrel_technical_note.rmd) needs as params. Mirrors
## the IDF/PBR report convention: this function computes, the Rmd only
## formats.
##
## Expects inputs/pbrSettings_LesserKestrel_BSH_DGY.R to already be sourced
## into the calling environment -- see run_pbr_lesser_kestrel_report.R.
##

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
})

source("R/pbr_functions.R")

run_pbr_lesser_kestrel_analysis <- function(fig_dir) {

  dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
  fig_dir <- normalizePath(fig_dir, winslash = "/")

  ## ---- 1. Literature-derived Rmax (Niel & Lebreton 2005) ------------------
  sensitivity_grid <- tidyr::expand_grid(
    s = s_range,
    alpha = alpha_scenarios
  ) %>%
    mutate(
      lambda_max = lambda_max_niel(s, alpha),
      Rmax = lambda_max - 1,
      pbr_uzbekistan = pbr_from_components(current_nmin, current_fr, lambda_max),
      pbr_wind_energy = pbr_uzbekistan * wind_energy_allocation_fraction
    ) %>%
    arrange(alpha, s)

  rmax_by_alpha <- sensitivity_grid %>%
    group_by(alpha) %>%
    summarise(
      Rmax_low = min(Rmax), Rmax_high = max(Rmax),
      pbr_wind_energy_low = min(pbr_wind_energy), pbr_wind_energy_high = max(pbr_wind_energy),
      .groups = "drop"
    )

  ## ---- 2. Capacity basis x Rmax basis: project threshold scenarios --------
  capacity_shares <- tibble::tibble(
    facility = facility_labels,
    capacity_mw = project_capacity_mw,
    share_nominal = project_capacity_mw / national_wind_capacity_nominal_mw,
    share_commissioned = project_capacity_mw / national_wind_capacity_commissioned_mw
  )

  pbr_wind_energy_current <- pbr_from_components(current_nmin, current_fr, 1 + current_rmax) *
    wind_energy_allocation_fraction

  threshold_scenarios <- tidyr::expand_grid(
    capacity_shares,
    rmax_basis = c("Current (0.29, borrowed)", "Literature, alpha=1", "Literature, alpha=2")
  ) %>%
    rowwise() %>%
    mutate(
      pbr_wind_energy = switch(
        rmax_basis,
        "Current (0.29, borrowed)" = pbr_wind_energy_current,
        "Literature, alpha=1" = mean(rmax_by_alpha$pbr_wind_energy_low[rmax_by_alpha$alpha == 1],
                                     rmax_by_alpha$pbr_wind_energy_high[rmax_by_alpha$alpha == 1]),
        "Literature, alpha=2" = mean(rmax_by_alpha$pbr_wind_energy_low[rmax_by_alpha$alpha == 2],
                                     rmax_by_alpha$pbr_wind_energy_high[rmax_by_alpha$alpha == 2])
      )
    ) %>%
    ungroup() %>%
    mutate(
      threshold_nominal_capacity = floor(pbr_wind_energy * share_nominal),
      threshold_commissioned_capacity = floor(pbr_wind_energy * share_commissioned)
    ) %>%
    select(facility, rmax_basis, threshold_nominal_capacity, threshold_commissioned_capacity)

  ## ---- 3. Real mortality evidence vs. threshold scenarios -----------------
  mortality_vs_thresholds <- real_mortality %>%
    left_join(pbr_thresholds, by = "facility")

  ## ---- 4. Figure: current/candidate thresholds vs. observed mortality -----
  bash_label <- facility_labels[1]
  comparison_points <- tibble::tibble(
    scenario = factor(
      c("Current threshold", "ACWA-proposed\n(commissioned capacity only)",
        "Literature Rmax only\n(alpha=1, nominal capacity)",
        "Literature Rmax only\n(alpha=2, nominal capacity)",
        "Literature Rmax + commissioned capacity\n(alpha=1)",
        "Literature Rmax + commissioned capacity\n(alpha=2)"),
      levels = c("Current threshold", "ACWA-proposed\n(commissioned capacity only)",
                 "Literature Rmax only\n(alpha=1, nominal capacity)",
                 "Literature Rmax only\n(alpha=2, nominal capacity)",
                 "Literature Rmax + commissioned capacity\n(alpha=1)",
                 "Literature Rmax + commissioned capacity\n(alpha=2)")
    ),
    threshold = c(
      pbr_thresholds$threshold[1],
      floor(pbr_wind_energy_current * capacity_shares$share_commissioned[1]),
      threshold_scenarios$threshold_nominal_capacity[threshold_scenarios$facility == bash_label &
                                                        threshold_scenarios$rmax_basis == "Literature, alpha=1"],
      threshold_scenarios$threshold_nominal_capacity[threshold_scenarios$facility == bash_label &
                                                        threshold_scenarios$rmax_basis == "Literature, alpha=2"],
      threshold_scenarios$threshold_commissioned_capacity[threshold_scenarios$facility == bash_label &
                                                             threshold_scenarios$rmax_basis == "Literature, alpha=1"],
      threshold_scenarios$threshold_commissioned_capacity[threshold_scenarios$facility == bash_label &
                                                             threshold_scenarios$rmax_basis == "Literature, alpha=2"]
    )
  )

  bash_mortality <- real_mortality %>% filter(facility == bash_label)

  fig_threshold_comparison <- file.path(fig_dir, "threshold_comparison_bash.png")
  ggsave(fig_threshold_comparison, width = 10, height = 5.5, dpi = 150, bg = "white", plot = {
    ggplot(comparison_points, aes(x = scenario, y = threshold)) +
      geom_col(fill = "grey70", width = 0.6) +
      geom_text(aes(label = threshold), vjust = -0.4, size = 3.5) +
      geom_hline(yintercept = bash_mortality$eoa_median, colour = "firebrick", linewidth = 0.8) +
      geom_rect(
        aes(xmin = -Inf, xmax = Inf, ymin = bash_mortality$eoa_ci_low, ymax = bash_mortality$eoa_ci_high),
        inherit.aes = FALSE, fill = "firebrick", alpha = 0.12
      ) +
      annotate("text", x = 0.9, y = bash_mortality$eoa_median, hjust = 0, vjust = -0.6,
               colour = "firebrick", size = 3.2,
               label = paste0("Observed mortality, PCFM Year 1 (EoA median ", bash_mortality$eoa_median,
                               ", 95% CI ", bash_mortality$eoa_ci_low, "-", bash_mortality$eoa_ci_high, ")")) +
      labs(
        x = NULL, y = "Lesser Kestrel fatalities/year (Bash/Bash-52)",
        title = "Candidate Project PBR thresholds vs. observed mortality",
        subtitle = "Shaded band: EoA 95% credible interval, PCFM Year 1"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(size = 7.5, angle = 20, hjust = 1, vjust = 1))
  })

  list(
    project_ref = project_ref,
    species_name = species_name,
    species_common_name = species_common_name,
    pbr_thresholds = pbr_thresholds,
    current_rmax = current_rmax,
    current_nmin = current_nmin,
    current_fr = current_fr,
    wind_energy_allocation_fraction = wind_energy_allocation_fraction,
    s_range = s_range,
    alpha_scenarios = alpha_scenarios,
    sensitivity_grid = sensitivity_grid,
    rmax_by_alpha = rmax_by_alpha,
    capacity_shares = capacity_shares,
    national_wind_capacity_nominal_mw = national_wind_capacity_nominal_mw,
    national_wind_capacity_commissioned_mw = national_wind_capacity_commissioned_mw,
    threshold_scenarios = threshold_scenarios,
    real_mortality = real_mortality,
    mortality_vs_thresholds = mortality_vs_thresholds,
    fig_threshold_comparison = fig_threshold_comparison
  )
}
