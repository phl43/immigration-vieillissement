# load packages
library(dplyr)
library(furrr)
library(ggplot2)
library(purrr)
library(readr)
library(scales)
library(tidyr)

# set reproducibility options
set.seed(123)
detected_cores <- suppressWarnings(parallel::detectCores())

if (is.na(detected_cores) || detected_cores < 1) {
  detected_cores <- 1
}

options(mc.cores = detected_cores)
options(future.globals.maxSize = 4 * 1024^3)

# ##############################################################################
# ################################ PARAMETERS ##################################
# ##############################################################################

# define projection and reference years
reference_year <- 2020
historical_end_year_france <- 2019
baseline_year_france <- 2020
projection_start_year_france <- baseline_year_france + 1
end_projection_year <- 2050

# define migration grids for simulation and charting
chart_rate_grid <- seq(0, 0.015, by = 0.001)
actual_rate_lookback_years <- 15
arrivals_effect_threshold <- 0.25
search_max_rate <- 0.3
search_oasr_tolerance <- 1e-6
search_rate_tolerance <- 1e-7
search_max_expansion_iterations <- 25
search_max_bisection_iterations <- 60

# define script paths
france_model_script <- "src/immigration_oasr_projection.R"
europe_model_script <- "src/eurostat_europe_oasr_projection.R"

# define output paths
orchestrator_results_dir <- "results"
csv_results_dir <- paste0(orchestrator_results_dir, "/csv")

france_historical_chart_path <- paste0(
  orchestrator_results_dir,
  "/france_oasr_historical_to_2019_fr.png"
)

france_historical_chart_path_en <- paste0(
  orchestrator_results_dir,
  "/france_oasr_historical_to_2019_en.png"
)

france_historical_projection_current_chart_path <- paste0(
  orchestrator_results_dir,
  "/france_oasr_historical_with_current_projection_2020_2050_fr.png"
)

france_historical_projection_current_chart_path_en <- paste0(
  orchestrator_results_dir,
  "/france_oasr_historical_with_current_projection_2020_2050_en.png"
)

france_projection_chart_path <- paste0(
  orchestrator_results_dir,
  "/france_oasr_historical_projection_subset_2020_2050_fr.png"
)

france_projection_chart_path_en <- paste0(
  orchestrator_results_dir,
  "/france_oasr_historical_projection_subset_2020_2050_en.png"
)

france_required_summary_path <- paste0(
  orchestrator_results_dir,
  "/france_required_migration_multiples_2050.csv"
)

europe_faceted_chart_path <- paste0(
  orchestrator_results_dir,
  "/eu_uk_oasr_historical_projection_faceted_subset_2020_2050_fr.png"
)

europe_faceted_chart_path_en <- paste0(
  orchestrator_results_dir,
  "/eu_uk_oasr_historical_projection_faceted_subset_2020_2050_en.png"
)

europe_required_summary_path <- paste0(
  orchestrator_results_dir,
  "/eu_uk_required_migration_multiples_2050.csv"
)

europe_required_summary_png_path <- paste0(
  orchestrator_results_dir,
  "/eu_uk_required_migration_multiples_2050_fr.png"
)

europe_required_summary_png_path_en <- paste0(
  orchestrator_results_dir,
  "/eu_uk_required_migration_multiples_2050_en.png"
)

europe_aging_effect_chart_path <- paste0(
  orchestrator_results_dir,
  "/eu_uk_oasr_aging_effect_avg_vs_zero_2020_2050_fr.png"
)

europe_aging_effect_chart_path_en <- paste0(
  orchestrator_results_dir,
  "/eu_uk_oasr_aging_effect_avg_vs_zero_2020_2050_en.png"
)

europe_required_multiples_bar_path <- paste0(
  orchestrator_results_dir,
  "/eu_uk_required_migration_multiples_bar_2050_fr.png"
)

europe_required_multiples_bar_path_en <- paste0(
  orchestrator_results_dir,
  "/eu_uk_required_migration_multiples_bar_2050_en.png"
)

europe_immigrant_arrivals_years_used_chart_path <- paste0(
  orchestrator_results_dir,
  "/eu_selected_foreign_born_arrivals_years_used_fr.png"
)

europe_immigrant_arrivals_years_used_chart_path_en <- paste0(
  orchestrator_results_dir,
  "/eu_selected_foreign_born_arrivals_years_used_en.png"
)

france_contribution_chart_path <- paste0(
  orchestrator_results_dir,
  "/contribution_rate_over_time_by_migration_fr.png"
)

france_contribution_chart_path_en <- paste0(
  orchestrator_results_dir,
  "/contribution_rate_over_time_by_migration_en.png"
)

france_replacement_chart_path <- paste0(
  orchestrator_results_dir,
  "/replacement_rate_over_time_by_migration_fr.png"
)

france_replacement_chart_path_en <- paste0(
  orchestrator_results_dir,
  "/replacement_rate_over_time_by_migration_en.png"
)

model_parameter_documentation_tex_path <- "model_parameter_estimation_documentation.tex"
model_parameter_documentation_pdf_path <- "model_parameter_estimation_documentation.pdf"

required_chart_paths <- c(
  france_historical_chart_path,
  france_historical_chart_path_en,
  france_historical_projection_current_chart_path,
  france_historical_projection_current_chart_path_en,
  france_projection_chart_path,
  france_projection_chart_path_en,
  europe_faceted_chart_path,
  europe_faceted_chart_path_en,
  europe_aging_effect_chart_path,
  europe_aging_effect_chart_path_en,
  europe_required_multiples_bar_path,
  europe_required_multiples_bar_path_en,
  europe_immigrant_arrivals_years_used_chart_path,
  europe_immigrant_arrivals_years_used_chart_path_en,
  france_contribution_chart_path,
  france_contribution_chart_path_en,
  france_replacement_chart_path,
  france_replacement_chart_path_en
)

required_csv_paths <- character()

# create output folder
dir.create(
  orchestrator_results_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  csv_results_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# ##############################################################################
# ################################ FUNCTIONS ###################################
# ##############################################################################

# remove files and folders from results except selected files
clean_results_directory <- function(
  results_dir,
  files_to_keep = character()
) {
  dir.create(
    results_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  existing_entries <- list.files(
    results_dir,
    all.files = TRUE,
    no.. = TRUE,
    full.names = TRUE
  )

  if (length(existing_entries) == 0) {
    return(invisible(NULL))
  }

  keep_entries <- character()

  if (length(files_to_keep) > 0) {
    keep_entries <- normalizePath(
      files_to_keep[file.exists(files_to_keep)],
      winslash = "/",
      mustWork = FALSE
    )
  }

  existing_entries_norm <- normalizePath(
    existing_entries,
    winslash = "/",
    mustWork = FALSE
  )

  entries_to_remove <- existing_entries[!(existing_entries_norm %in% keep_entries)]

  walk(
    entries_to_remove,
    ~ unlink(.x, recursive = TRUE, force = TRUE)
  )
}

# convert a french chart title into a filesystem-safe csv file name
build_chart_csv_path <- function(
  csv_dir,
  chart_title
) {
  safe_title <- chart_title
  safe_title <- gsub("\n", " ", safe_title)
  safe_title <- gsub(":", " -", safe_title)
  safe_title <- gsub("/", "-", safe_title)
  safe_title <- gsub("[\"`]", "", safe_title)
  safe_title <- gsub("\\s+", " ", safe_title)
  safe_title <- trimws(safe_title)

  paste0(
    csv_dir,
    "/",
    safe_title,
    ".csv"
  )
}

# export a chart dataset to the csv results folder and register it for cleanup
write_chart_data_csv <- function(
  data,
  chart_title,
  csv_dir = csv_results_dir
) {
  dir.create(
    csv_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  output_path <- build_chart_csv_path(
    csv_dir = csv_dir,
    chart_title = chart_title
  )

  readr::write_csv(
    data,
    output_path
  )

  required_csv_paths <<- unique(c(required_csv_paths, output_path))

  invisible(output_path)
}

# compute an average migration rate on the last n available years
compute_actual_rate_last_n_years <- function(
  data,
  year_col,
  rate_col,
  lookback_years
) {
  data %>%
    filter(!is.na(.data[[year_col]]), !is.na(.data[[rate_col]])) %>%
    arrange(.data[[year_col]]) %>%
    slice_tail(n = lookback_years) %>%
    summarize(
      actual_rate = mean(.data[[rate_col]], na.rm = TRUE),
      year_start = min(.data[[year_col]], na.rm = TRUE),
      year_end = max(.data[[year_col]], na.rm = TRUE),
      year_count = n()
    )
}

# replace the closest scenario by the highlighted actual rate
build_scenario_grid_with_highlight <- function(
  base_rates,
  highlighted_rate
) {
  scenario_rates <- base_rates

  if (!is.na(highlighted_rate)) {
    closest_rate_index <- which.min(abs(scenario_rates - highlighted_rate))
    scenario_rates[closest_rate_index] <- highlighted_rate
  }

  sort(unique(c(scenario_rates, 0)))
}

# find a bracket [low, high] around a target oasr value
find_rate_bracket <- function(
  evaluated_points,
  target_oasr
) {
  clean_points <- evaluated_points %>%
    filter(!is.na(rate), !is.na(oasr)) %>%
    arrange(rate) %>%
    distinct(rate, .keep_all = TRUE)

  if (nrow(clean_points) < 2) {
    return(NULL)
  }

  crossing_index <- which(
    (clean_points$oasr[-nrow(clean_points)] - target_oasr) *
      (clean_points$oasr[-1] - target_oasr) <= 0
  )

  if (length(crossing_index) == 0) {
    return(NULL)
  }

  idx <- crossing_index[1]

  list(
    rate_low = clean_points$rate[idx],
    oasr_low = clean_points$oasr[idx],
    rate_high = clean_points$rate[idx + 1],
    oasr_high = clean_points$oasr[idx + 1]
  )
}

# search for a required migration rate by iterating model projections
search_required_rate <- function(
  target_oasr,
  actual_rate,
  seed_curve,
  evaluate_oasr_at_rate,
  min_rate = 0,
  max_rate = 0.3,
  oasr_tolerance = 1e-6,
  rate_tolerance = 1e-7,
  max_expansion_iterations = 25,
  max_bisection_iterations = 60
) {
  if (is.na(target_oasr)) {
    return(list(required_rate = NA_real_, status = "missing_target"))
  }

  if (is.null(evaluate_oasr_at_rate) || !is.function(evaluate_oasr_at_rate)) {
    return(list(required_rate = NA_real_, status = "missing_evaluator"))
  }

  if (!is.data.frame(seed_curve)) {
    seed_curve <- tibble(
      rate = numeric(),
      oasr = numeric()
    )
  }

  evaluated_points <- seed_curve %>%
    select(rate, oasr) %>%
    filter(
      !is.na(rate),
      !is.na(oasr),
      rate >= min_rate,
      rate <= max_rate
    ) %>%
    group_by(rate) %>%
    summarize(oasr = mean(oasr, na.rm = TRUE), .groups = "drop") %>%
    arrange(rate)

  evaluate_rate <- function(rate_value) {
    clamped_rate <- pmin(pmax(rate_value, min_rate), max_rate)

    existing_index <- which(abs(evaluated_points$rate - clamped_rate) < 1e-12)

    if (length(existing_index) > 0) {
      return(evaluated_points$oasr[existing_index[1]])
    }

    oasr_value <- tryCatch(
      evaluate_oasr_at_rate(clamped_rate),
      error = function(...) NA_real_
    )

    evaluated_points <<- evaluated_points %>%
      bind_rows(
        tibble(
          rate = clamped_rate,
          oasr = oasr_value
        )
      ) %>%
      group_by(rate) %>%
      summarize(oasr = mean(oasr, na.rm = TRUE), .groups = "drop") %>%
      arrange(rate)

    oasr_value
  }

  evaluate_rate(min_rate)

  if (!is.na(actual_rate)) {
    evaluate_rate(actual_rate)
  }

  if (nrow(evaluated_points) == 0 || all(is.na(evaluated_points$oasr))) {
    return(list(required_rate = NA_real_, status = "search_evaluation_failed"))
  }

  exact_match <- evaluated_points %>%
    filter(abs(oasr - target_oasr) <= oasr_tolerance) %>%
    arrange(abs(rate - actual_rate))

  if (nrow(exact_match) > 0) {
    return(
      list(
        required_rate = exact_match$rate[1],
        status = "search_exact"
      )
    )
  }

  bracket <- find_rate_bracket(
    evaluated_points = evaluated_points,
    target_oasr = target_oasr
  )

  expansion_iteration <- 0

  while (is.null(bracket) && expansion_iteration < max_expansion_iterations) {
    current_max_rate <- max(evaluated_points$rate, na.rm = TRUE)

    if (current_max_rate >= max_rate - rate_tolerance) {
      break
    }

    expansion_step <- max(0.001, 0.5 * pmax(current_max_rate, actual_rate, 0.001))
    candidate_rate <- pmin(max_rate, current_max_rate + expansion_step)
    evaluate_rate(candidate_rate)

    bracket <- find_rate_bracket(
      evaluated_points = evaluated_points,
      target_oasr = target_oasr
    )

    expansion_iteration <- expansion_iteration + 1
  }

  if (is.null(bracket)) {
    min_oasr <- min(evaluated_points$oasr, na.rm = TRUE)
    max_oasr <- max(evaluated_points$oasr, na.rm = TRUE)

    if (target_oasr > max_oasr) {
      return(list(required_rate = NA_real_, status = "search_unreachable_high"))
    }

    if (target_oasr < min_oasr) {
      return(list(required_rate = NA_real_, status = "search_unreachable_low"))
    }

    return(list(required_rate = NA_real_, status = "search_no_bracket"))
  }

  rate_low <- bracket$rate_low
  rate_high <- bracket$rate_high
  value_low <- bracket$oasr_low - target_oasr
  value_high <- bracket$oasr_high - target_oasr

  if (abs(value_low) <= oasr_tolerance) {
    return(list(required_rate = rate_low, status = "search_exact"))
  }

  if (abs(value_high) <= oasr_tolerance) {
    return(list(required_rate = rate_high, status = "search_exact"))
  }

  for (bisection_iteration in seq_len(max_bisection_iterations)) {
    rate_mid <- (rate_low + rate_high) / 2
    oasr_mid <- evaluate_rate(rate_mid)

    if (is.na(oasr_mid)) {
      return(list(required_rate = NA_real_, status = "search_evaluation_failed"))
    }

    value_mid <- oasr_mid - target_oasr

    if (abs(value_mid) <= oasr_tolerance || abs(rate_high - rate_low) <= rate_tolerance) {
      return(
        list(
          required_rate = rate_mid,
          status = "search_bisection"
        )
      )
    }

    if (value_low * value_mid <= 0) {
      rate_high <- rate_mid
      value_high <- value_mid
    } else {
      rate_low <- rate_mid
      value_low <- value_mid
    }
  }

  list(
    required_rate = (rate_low + rate_high) / 2,
    status = "search_max_iterations"
  )
}

# estimate a required migration rate by country using the search routine
estimate_required_rate_with_search <- function(
  geo_code,
  target_oasr,
  actual_rate,
  seed_curve,
  end_oasr_evaluator_by_geo,
  min_rate = 0,
  max_rate = 0.3,
  oasr_tolerance = 1e-6,
  rate_tolerance = 1e-7,
  max_expansion_iterations = 25,
  max_bisection_iterations = 60
) {
  evaluator <- end_oasr_evaluator_by_geo[[geo_code]]

  if (is.null(evaluator) || !is.function(evaluator)) {
    return(list(required_rate = NA_real_, status = "missing_evaluator"))
  }

  search_required_rate(
    target_oasr = target_oasr,
    actual_rate = actual_rate,
    seed_curve = seed_curve,
    evaluate_oasr_at_rate = evaluator,
    min_rate = min_rate,
    max_rate = max_rate,
    oasr_tolerance = oasr_tolerance,
    rate_tolerance = rate_tolerance,
    max_expansion_iterations = max_expansion_iterations,
    max_bisection_iterations = max_bisection_iterations
  )
}

# run france projections for a vector of immigrant migration rates
run_france_projection_grid <- function(
  france_env,
  scenario_rates,
  employment_rates = france_env$employment_rates_oasr,
  wage_ratios = france_env$wage_ratios_oasr
) {
  map_dfr(
    scenario_rates,
    function(rate_value) {
      france_env$project_support_ratio_time_series(
        net_migration_rate_immigrant = rate_value,
        net_migration_rate_non_immigrant = france_env$avg_net_migration_rate_non_immigrant,
        pop_native_m = france_env$pop_native_m,
        pop_native_f = france_env$pop_native_f,
        pop_imm_m = france_env$pop_imm_m,
        pop_imm_f = france_env$pop_imm_f,
        asfr_native = france_env$asfr_native,
        asfr_imm = france_env$asfr_immigrant,
        mort_m = france_env$mort_m,
        mort_f = france_env$mort_f,
        inflow_profile_imm_m = france_env$inflow_profile_imm_m,
        inflow_profile_imm_f = france_env$inflow_profile_imm_f,
        outflow_profile_imm_m = france_env$outflow_profile_imm_m,
        outflow_profile_imm_f = france_env$outflow_profile_imm_f,
        inflow_profile_non_m = france_env$inflow_profile_non_m,
        inflow_profile_non_f = france_env$inflow_profile_non_f,
        outflow_profile_non_m = france_env$outflow_profile_non_m,
        outflow_profile_non_f = france_env$outflow_profile_non_f,
        gross_rate_immigrant = france_env$gross_rate_immigrant,
        gross_rate_non_immigrant = france_env$gross_rate_non_immigrant,
        rate_native = employment_rates$rate_native,
        rate_immigrant = employment_rates$rate_immigrant,
        ratio_native = wage_ratios$ratio_native,
        ratio_immigrant = wage_ratios$ratio_immigrant,
        start_year = france_env$start_year,
        end_year = france_env$end_year,
        sex_ratio_at_birth = france_env$sex_ratio_at_birth
      )
    }
  )
}

# build a fast evaluator for france oasr in a target year at a given migration rate
build_france_end_oasr_evaluator <- function(
  france_env,
  end_year,
  employment_rates = france_env$employment_rates_oasr,
  wage_ratios = france_env$wage_ratios_oasr
) {
  function(rate_value) {
    france_env$project_support_ratio_time_series(
      net_migration_rate_immigrant = rate_value,
      net_migration_rate_non_immigrant = france_env$avg_net_migration_rate_non_immigrant,
      pop_native_m = france_env$pop_native_m,
      pop_native_f = france_env$pop_native_f,
      pop_imm_m = france_env$pop_imm_m,
      pop_imm_f = france_env$pop_imm_f,
      asfr_native = france_env$asfr_native,
      asfr_imm = france_env$asfr_immigrant,
      mort_m = france_env$mort_m,
      mort_f = france_env$mort_f,
      inflow_profile_imm_m = france_env$inflow_profile_imm_m,
      inflow_profile_imm_f = france_env$inflow_profile_imm_f,
      outflow_profile_imm_m = france_env$outflow_profile_imm_m,
      outflow_profile_imm_f = france_env$outflow_profile_imm_f,
      inflow_profile_non_m = france_env$inflow_profile_non_m,
      inflow_profile_non_f = france_env$inflow_profile_non_f,
      outflow_profile_non_m = france_env$outflow_profile_non_m,
      outflow_profile_non_f = france_env$outflow_profile_non_f,
      gross_rate_immigrant = france_env$gross_rate_immigrant,
      gross_rate_non_immigrant = france_env$gross_rate_non_immigrant,
      rate_native = employment_rates$rate_native,
      rate_immigrant = employment_rates$rate_immigrant,
      ratio_native = wage_ratios$ratio_native,
      ratio_immigrant = wage_ratios$ratio_immigrant,
      start_year = france_env$start_year,
      end_year = france_env$end_year,
      sex_ratio_at_birth = france_env$sex_ratio_at_birth
    ) %>%
      filter(year == end_year) %>%
      summarize(oasr = first(support_ratio)) %>%
      pull(oasr)
  }
}

# build a fast evaluator for country oasr in a target year at a given migration rate
build_europe_end_oasr_evaluator <- function(
  europe_env,
  simulation_inputs,
  end_year
) {
  function(rate_value) {
    europe_env$project_oasr_time_series(
      population_native_male_start = simulation_inputs$population_native_male_start,
      population_native_female_start = simulation_inputs$population_native_female_start,
      population_foreign_male_start = simulation_inputs$population_foreign_male_start,
      population_foreign_female_start = simulation_inputs$population_foreign_female_start,
      fertility_native = simulation_inputs$fertility_native,
      fertility_foreign = simulation_inputs$fertility_foreign,
      mortality_male = simulation_inputs$mortality_male,
      mortality_female = simulation_inputs$mortality_female,
      immigration_profile_immigrant_male = simulation_inputs$immigration_profile_immigrant_male,
      immigration_profile_immigrant_female = simulation_inputs$immigration_profile_immigrant_female,
      emigration_profile_immigrant_male = simulation_inputs$emigration_profile_immigrant_male,
      emigration_profile_immigrant_female = simulation_inputs$emigration_profile_immigrant_female,
      immigration_profile_non_immigrant_male = simulation_inputs$immigration_profile_non_immigrant_male,
      immigration_profile_non_immigrant_female = simulation_inputs$immigration_profile_non_immigrant_female,
      emigration_profile_non_immigrant_male = simulation_inputs$emigration_profile_non_immigrant_male,
      emigration_profile_non_immigrant_female = simulation_inputs$emigration_profile_non_immigrant_female,
      net_migration_rate_immigrant = rate_value,
      net_migration_rate_non_immigrant = simulation_inputs$net_migration_rate_non_immigrant,
      start_year = simulation_inputs$start_year,
      end_year = simulation_inputs$end_year,
      sex_ratio_at_birth = simulation_inputs$sex_ratio_at_birth
    ) %>%
      filter(year == end_year) %>%
      summarize(oasr = first(support_ratio)) %>%
      pull(oasr)
  }
}

# format multiplicative values for table export
format_multiple_label <- function(
  multiple_value,
  status_value
) {
  status_value <- status_value

  if (is.na(multiple_value)) {
    return("n/a")
  }

  paste0(sprintf("%.2f", multiple_value), "x")
}

# format percentages in french style
format_percent_fr <- function(
  values,
  accuracy = 0.01
) {
  scales::label_percent(
    accuracy = accuracy,
    decimal.mark = ",",
    suffix = " %"
  )(values)
}

# build a png table from the required-rate summary
plot_required_multiple_table <- function(
  summary_data,
  plot_title
) {
  plot_data <- summary_data %>%
    arrange(country_name) %>%
    transmute(
      country_name,
      actual_rate = scales::percent(actual_rate, accuracy = 0.01),
      multiple_to_cancel_aging = map2_chr(
        multiple_to_cancel_aging,
        status_to_cancel_aging,
        format_multiple_label
      ),
      multiple_for_50pct_mitigation = map2_chr(
        multiple_for_50pct_mitigation,
        status_for_50pct_mitigation,
        format_multiple_label
      )
    ) %>%
    mutate(
      country_name = factor(
        country_name,
        levels = rev(unique(country_name))
      )
    ) %>%
    pivot_longer(
      cols = c(
        actual_rate,
        multiple_to_cancel_aging,
        multiple_for_50pct_mitigation
      ),
      names_to = "metric",
      values_to = "value_label"
    ) %>%
    mutate(
      metric = recode(
        metric,
        actual_rate = "actual rate",
        multiple_to_cancel_aging = "multiple to cancel aging by 2050",
        multiple_for_50pct_mitigation = "multiple for 50% aging mitigation by 2050"
      ),
      metric = factor(
        metric,
        levels = c(
          "actual rate",
          "multiple to cancel aging by 2050",
          "multiple for 50% aging mitigation by 2050"
        )
      )
    )

  ggplot(
    plot_data,
    aes(
      x = metric,
      y = country_name
    )
  ) +
    geom_tile(
      fill = "white",
      color = "grey80"
    ) +
    geom_text(
      aes(label = value_label),
      size = 3
    ) +
    theme_bw() +
    ggtitle(plot_title) +
    xlab("") +
    ylab("Country") +
    theme(
      plot.title = element_text(hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      axis.text.x = element_text(angle = 15, vjust = 0.9, hjust = 1),
      legend.title = element_text(hjust = 0.5),
      panel.grid = element_blank()
    ) +
    labs(
      caption = paste0(
        "Source: INSEE (France model), Eurostat (EU model), and ONS LTIM table 1 (UK migration rates) - Chart by Philippe Lemoine (@phl43)\n",
        "note: required rates are estimated with iterative scenario search and direct model evaluations"
      )
    )
}

# build a french table chart from the required-rate summary
plot_required_multiple_table_fr <- function(
  summary_data,
  plot_title
) {
  plot_data <- summary_data %>%
    arrange(country_name) %>%
    transmute(
      country_name,
      actual_rate = format_percent_fr(actual_rate, accuracy = 0.01),
      multiple_to_cancel_aging = map2_chr(
        multiple_to_cancel_aging,
        status_to_cancel_aging,
        format_multiple_label
      ),
      multiple_for_50pct_mitigation = map2_chr(
        multiple_for_50pct_mitigation,
        status_for_50pct_mitigation,
        format_multiple_label
      )
    ) %>%
    mutate(
      country_name = factor(
        country_name,
        levels = rev(unique(country_name))
      )
    ) %>%
    pivot_longer(
      cols = c(
        actual_rate,
        multiple_to_cancel_aging,
        multiple_for_50pct_mitigation
      ),
      names_to = "metric",
      values_to = "value_label"
    ) %>%
    mutate(
      metric = recode(
        metric,
        actual_rate = "taux effectif",
        multiple_to_cancel_aging = "multiple pour annuler le vieillissement en 2050",
        multiple_for_50pct_mitigation = "multiple pour réduire de 50 % l'effet du vieillissement en 2050"
      ),
      metric = factor(
        metric,
        levels = c(
          "taux effectif",
          "multiple pour annuler le vieillissement en 2050",
          "multiple pour réduire de 50 % l'effet du vieillissement en 2050"
        )
      )
    )

  ggplot(
    plot_data,
    aes(
      x = metric,
      y = country_name
    )
  ) +
    geom_tile(
      fill = "white",
      color = "grey80"
    ) +
    geom_text(
      aes(label = value_label),
      size = 3
    ) +
    theme_bw() +
    ggtitle(plot_title) +
    xlab("") +
    ylab("Pays") +
    theme(
      plot.title = element_text(hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      axis.text.x = element_text(angle = 15, vjust = 0.9, hjust = 1),
      legend.title = element_text(hjust = 0.5),
      panel.grid = element_blank()
    ) +
    labs(
      caption = paste0(
        "Sources : INSEE (modèle France), Eurostat (modèle UE), et ONS LTIM table 1 (taux migratoires du Royaume-Uni) - Graphique : Philippe Lemoine (@phl43)\n",
        "note : les taux requis sont estimés par recherche itérative et évaluations directes du modèle"
      )
    )
}

# build a french time-series plot with right-edge labels for migration scenarios
plot_rate_time_series_fr <- function(
  data,
  value_col,
  plot_title,
  y_label,
  start_year,
  end_year,
  rate_col = "net_migration_rate_immigrant",
  highlighted_rate = NULL
) {
  if (is.null(highlighted_rate)) {
    plot_data <- data %>%
      mutate(scenario_type = "regular")
  } else {
    plot_data <- data %>%
      mutate(
        scenario_type = if_else(
          abs(.data[[rate_col]] - highlighted_rate) < 1e-12,
          "highlighted",
          "regular"
        )
      )
  }

  label_data <- plot_data %>%
    filter(year == end_year) %>%
    mutate(
      label = format_percent_fr(.data[[rate_col]], accuracy = 0.01)
    )

  ggplot(
    plot_data,
    aes(
      x = year,
      y = .data[[value_col]],
      group = .data[[rate_col]],
      color = scenario_type
    )
  ) +
    geom_line(linewidth = 1, alpha = 0.7) +
    geom_text(
      data = label_data,
      aes(label = label, color = scenario_type),
      hjust = -0.05,
      size = 2.8
    ) +
    scale_color_manual(
      values = c(
        regular = "steelblue",
        highlighted = "#E69F00"
      ),
      guide = "none"
    ) +
    theme_bw() +
    ggtitle(plot_title) +
    xlab("Année") +
    ylab(y_label) +
    scale_x_continuous(
      limits = c(start_year, end_year + 1),
      breaks = seq(start_year, end_year, by = 5)
    ) +
    theme(
      plot.title = element_text(hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      axis.text.x = element_text(angle = 90, vjust = 0.5),
      legend.title = element_text(hjust = 0.5)
    )
}

# build a french faceted oasr plot by country
plot_faceted_oasr_fr <- function(
  historical_data,
  projection_data,
  metadata_data,
  common_start_year,
  end_projection_year
) {
  projection_regular <- projection_data %>%
    filter(scenario_type == "regular")

  projection_highlighted <- projection_data %>%
    filter(scenario_type == "highlighted")

  vline_data <- metadata_data %>%
    select(country_name, projection_start_year) %>%
    distinct()

  ggplot() +
    geom_line(
      data = projection_regular,
      aes(
        x = year,
        y = support_ratio,
        group = net_migration_rate,
        color = "scénarios réguliers"
      ),
      linewidth = 0.55,
      alpha = 0.35
    ) +
    geom_line(
      data = projection_highlighted,
      aes(
        x = year,
        y = support_ratio,
        group = net_migration_rate,
        color = "scénario moyenne sur 15 ans"
      ),
      linewidth = 0.9,
      alpha = 0.9
    ) +
    geom_line(
      data = historical_data,
      aes(
        x = year,
        y = support_ratio,
        color = "historique"
      ),
      linewidth = 0.8
    ) +
    geom_vline(
      data = vline_data,
      aes(xintercept = projection_start_year - 0.5),
      linetype = "dashed",
      color = "grey40",
      linewidth = 0.35
    ) +
    facet_wrap(
      facets = vars(country_name),
      ncol = 4,
      scales = "free_y"
    ) +
    scale_color_manual(
      values = c(
        "historique" = "black",
        "scénarios réguliers" = "steelblue",
        "scénario moyenne sur 15 ans" = "#E69F00"
      ),
      name = "séries"
    ) +
    theme_bw() +
    ggtitle("Ratio de soutien démographique des seniors dans le temps par pays") +
    xlab("Année") +
    ylab("Ratio de soutien démographique (15-64 / 65+)") +
    scale_x_continuous(
      limits = c(common_start_year, end_projection_year),
      breaks = seq(common_start_year, end_projection_year, by = 10)
    ) +
    theme(
      plot.title = element_text(hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      axis.text.x = element_text(angle = 90, vjust = 0.5, size = 7),
      axis.text.y = element_text(size = 7),
      strip.text = element_text(size = 9),
      legend.title = element_text(hjust = 0.5),
      legend.position = "bottom"
    ) +
    labs(
      caption = paste0(
        "Source : Eurostat (demo_pjanbroad, demo_pjan, migr_pop4ctb, demo_facbc, demo_magec, migr_imm4ctb, migr_emi4ctb) - Graphique : Philippe Lemoine (@phl43)\n",
        "note : toutes les facettes commencent en ",
        common_start_year
      )
    )
}

# build a horizontal bar chart for the aging-mitigation metric by country in french
plot_oasr_aging_effect_bar_fr <- function(
  oasr_aging_effect_data,
  start_year,
  end_year
) {
  plot_data <- oasr_aging_effect_data %>%
    mutate(
      country_name = factor(
        country_name,
        levels = country_name[order(mitigation_effect)]
      ),
      effect_sign = if_else(
        mitigation_effect >= 0,
        "vieillissement atténué par l'immigration actuelle",
        "vieillissement aggravé par l'immigration actuelle"
      ),
      label_value = if_else(
        is.na(mitigation_effect),
        "n/a",
        format_percent_fr(mitigation_effect, accuracy = 0.1)
      )
    )

  ggplot(
    plot_data,
    aes(
      x = country_name,
      y = 100 * mitigation_effect,
      fill = effect_sign
    )
  ) +
    geom_col(width = 0.8) +
    geom_hline(
      yintercept = 0,
      linetype = "dashed",
      color = "grey40",
      linewidth = 0.4
    ) +
    geom_text(
      aes(
        y = (100 * mitigation_effect) / 2,
        label = label_value
      ),
      color = "white",
      size = 3
    ) +
    coord_flip() +
    scale_fill_manual(
      values = c(
        "vieillissement atténué par l'immigration actuelle" = "#377eb8",
        "vieillissement aggravé par l'immigration actuelle" = "#e69f00"
      ),
      name = "effet"
    ) +
    theme_bw() +
    ggtitle("Effet de l'immigration actuelle sur l'impact du vieillissement en 2050") +
    xlab("Pays") +
    ylab("Effet atténuateur sur le vieillissement (1 - A_actuel / A_zéro, %)") +
    theme(
      plot.title = element_text(hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      axis.text.x = element_text(angle = 0, vjust = 0.5),
      legend.title = element_text(hjust = 0.5)
    ) +
    labs(
      caption = paste0(
        "Sources : INSEE (modèle France), Eurostat (modèle UE), et ONS LTIM table 1 (taux migratoires du Royaume-Uni) - Graphique : Philippe Lemoine (@phl43)\n",
        "note : A = oasr en ",
        start_year,
        " - oasr en ",
        end_year,
        "\n",
        "effet atténuateur = 1 - (A à immigration actuelle / A à immigration nulle)"
      )
    )
}

# build a horizontal bar chart for the aging-mitigation metric by country
plot_oasr_aging_effect_bar <- function(
  oasr_aging_effect_data,
  start_year,
  end_year
) {
  plot_data <- oasr_aging_effect_data %>%
    mutate(
      country_name = factor(
        country_name,
        levels = country_name[order(mitigation_effect)]
      ),
      effect_sign = if_else(
        mitigation_effect >= 0,
        "aging mitigated by current immigration",
        "aging worsened by current immigration"
      ),
      label_value = if_else(
        is.na(mitigation_effect),
        "n/a",
        paste0(sprintf("%.1f", 100 * mitigation_effect), "%")
      )
    )

  ggplot(
    plot_data,
    aes(
      x = country_name,
      y = 100 * mitigation_effect,
      fill = effect_sign
    )
  ) +
    geom_col(width = 0.8) +
    geom_hline(
      yintercept = 0,
      linetype = "dashed",
      color = "grey40",
      linewidth = 0.4
    ) +
    geom_text(
      aes(
        y = (100 * mitigation_effect) / 2,
        label = label_value
      ),
      color = "white",
      size = 3
    ) +
    coord_flip() +
    scale_fill_manual(
      values = c(
        "aging mitigated by current immigration" = "#377eb8",
        "aging worsened by current immigration" = "#e69f00"
      ),
      name = "effect"
    ) +
    theme_bw() +
    ggtitle("Effect of current immigration on aging impact in 2050") +
    xlab("Country") +
    ylab("Mitigating effect on aging (1 - A_current / A_zero, %)") +
    theme(
      plot.title = element_text(hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      axis.text.x = element_text(angle = 0, vjust = 0.5),
      legend.title = element_text(hjust = 0.5)
    ) +
    labs(
      caption = paste0(
        "Source: INSEE (France model), Eurostat (EU model), and ONS LTIM table 1 (UK migration rates) - Chart by Philippe Lemoine (@phl43)\n",
        "note: A = oasr in ",
        start_year,
        " - oasr in ",
        end_year,
        "\n",
        "mitigating effect = 1 - (A at current immigration / A at zero immigration)"
      )
    )
}

# build a grouped bar chart for required migration-rate multiples by country in french
plot_required_multiples_bar_fr <- function(summary_data) {
  plot_data <- summary_data %>%
    select(
      country_name,
      multiple_to_cancel_aging,
      multiple_for_50pct_mitigation
    ) %>%
    pivot_longer(
      cols = c(
        multiple_to_cancel_aging,
        multiple_for_50pct_mitigation
      ),
      names_to = "target",
      values_to = "multiple"
    ) %>%
    mutate(
      target = recode(
        target,
        multiple_to_cancel_aging = "annuler la mesure de vieillissement A en 2050",
        multiple_for_50pct_mitigation = "réduire la mesure de vieillissement A de 50 % en 2050"
      ),
      country_name = factor(
        country_name,
        levels = summary_data %>%
          arrange(desc(multiple_to_cancel_aging)) %>%
          pull(country_name)
      ),
      label_value = if_else(
        is.na(multiple),
        "n/a",
        paste0(gsub("\\.", ",", sprintf("%.2f", multiple)), "x")
      )
    )

  ggplot(
    plot_data,
    aes(
      x = country_name,
      y = multiple,
      fill = target
    )
  ) +
    geom_col(
      position = position_dodge(width = 0.8),
      width = 0.75
    ) +
    geom_text(
      aes(label = label_value),
      position = position_dodge(width = 0.8),
      hjust = -0.1,
      size = 2.8
    ) +
    coord_flip() +
    scale_fill_manual(
      values = c(
        "annuler la mesure de vieillissement A en 2050" = "#1b9e77",
        "réduire la mesure de vieillissement A de 50 % en 2050" = "#d95f02"
      ),
      name = "objectif"
    ) +
    theme_bw() +
    ggtitle("Multiples de taux migratoires requis par pays en 2050") +
    xlab("Pays") +
    ylab("Multiple du taux actuel de migration nette des immigrés") +
    theme(
      plot.title = element_text(hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      axis.text.x = element_text(angle = 0, vjust = 0.5),
      legend.title = element_text(hjust = 0.5),
      legend.position = "bottom"
    ) +
    labs(
      caption = paste0(
        "Sources : INSEE (modèle France), Eurostat (modèle UE), et ONS LTIM table 1 (taux migratoires du Royaume-Uni) - Graphique : Philippe Lemoine (@phl43)\n",
        "note : A = oasr en 2020 - oasr en 2050\n",
        "objectif 1 résout 1 - A_cible / A_zéro = 1 ; objectif 2 résout 1 - A_cible / A_zéro = 0,5\n",
        "les valeurs reposent uniquement sur le taux migratoire net des immigrés, avec le taux des non-immigrés maintenu constant"
      )
    )
}

# build a grouped bar chart for required migration-rate multiples by country
plot_required_multiples_bar <- function(summary_data) {
  plot_data <- summary_data %>%
    select(
      country_name,
      multiple_to_cancel_aging,
      multiple_for_50pct_mitigation
    ) %>%
    pivot_longer(
      cols = c(
        multiple_to_cancel_aging,
        multiple_for_50pct_mitigation
      ),
      names_to = "target",
      values_to = "multiple"
    ) %>%
    mutate(
      target = recode(
        target,
        multiple_to_cancel_aging = "cancel aging measure A by 2050",
        multiple_for_50pct_mitigation = "reduce aging measure A by 50% by 2050"
      ),
      country_name = factor(
        country_name,
        levels = summary_data %>%
          arrange(desc(multiple_to_cancel_aging)) %>%
          pull(country_name)
      ),
      label_value = if_else(
        is.na(multiple),
        "n/a",
        paste0(sprintf("%.2f", multiple), "x")
      )
    )

  ggplot(
    plot_data,
    aes(
      x = country_name,
      y = multiple,
      fill = target
    )
  ) +
    geom_col(
      position = position_dodge(width = 0.8),
      width = 0.75
    ) +
    geom_text(
      aes(label = label_value),
      position = position_dodge(width = 0.8),
      hjust = -0.1,
      size = 2.8
    ) +
    coord_flip() +
    scale_fill_manual(
      values = c(
        "cancel aging measure A by 2050" = "#1b9e77",
        "reduce aging measure A by 50% by 2050" = "#d95f02"
      ),
      name = "target"
    ) +
    theme_bw() +
    ggtitle("Required immigration-rate multiples by country in 2050") +
    xlab("Country") +
    ylab("Multiple of current immigrant net migration rate") +
    theme(
      plot.title = element_text(hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      axis.text.x = element_text(angle = 0, vjust = 0.5),
      legend.title = element_text(hjust = 0.5),
      legend.position = "bottom"
    ) +
    labs(
      caption = paste0(
        "Source: INSEE (France model), Eurostat (EU model), and ONS LTIM table 1 (UK migration rates) - Chart by Philippe Lemoine (@phl43)\n",
        "note: A = oasr in 2020 - oasr in 2050\n",
        "target 1 solves 1 - A_target / A_zero = 1; target 2 solves 1 - A_target / A_zero = 0.5\n",
        "values are based on immigrant net migration rates only, with non-immigrant rates held constant"
      )
    )
}

# compute required-rate targets and multiples by country
build_required_summary <- function(
  projection_data,
  metadata_data,
  reference_data,
  end_year,
  end_oasr_evaluator_by_geo,
  search_min_rate = 0,
  search_max_rate = 0.3,
  search_oasr_tolerance = 1e-6,
  search_rate_tolerance = 1e-7,
  search_max_expansion_iterations = 25,
  search_max_bisection_iterations = 60
) {
  oasr_end_data <- projection_data %>%
    filter(year == end_year) %>%
    transmute(
      geo,
      country_name,
      rate = net_migration_rate,
      oasr = support_ratio
    )

  oasr_zero_data <- oasr_end_data %>%
    filter(abs(rate) < 1e-12) %>%
    group_by(geo, country_name) %>%
    summarize(
      oasr_zero = first(oasr),
      .groups = "drop"
    )

  summary_base <- metadata_data %>%
    select(
      geo,
      country_name,
      actual_rate = avg_actual_net_migration_rate,
      actual_rate_year_start,
      actual_rate_year_end,
      actual_rate_year_count
    ) %>%
    left_join(reference_data, by = "geo") %>%
    left_join(oasr_zero_data, by = c("geo", "country_name")) %>%
    mutate(
      aging_measure_zero = if_else(
        !is.na(oasr_reference) & !is.na(oasr_zero),
        oasr_reference - oasr_zero,
        NA_real_
      ),
      target_aging_measure_cancel_mitigation = if_else(
        !is.na(aging_measure_zero),
        0,
        NA_real_
      ),
      target_aging_measure_50pct_mitigation = if_else(
        !is.na(aging_measure_zero),
        0.5 * aging_measure_zero,
        NA_real_
      ),
      target_oasr_cancel_aging = if_else(
        !is.na(target_aging_measure_cancel_mitigation),
        oasr_reference - target_aging_measure_cancel_mitigation,
        NA_real_
      ),
      target_oasr_50pct_mitigation = if_else(
        !is.na(target_aging_measure_50pct_mitigation),
        oasr_reference - target_aging_measure_50pct_mitigation,
        NA_real_
      )
    )

  seed_curve_data <- oasr_end_data %>%
    group_by(geo, country_name) %>%
    summarize(
      seed_curve = list(tibble(rate = rate, oasr = oasr)),
      .groups = "drop"
    )

  required_search_data <- summary_base %>%
    left_join(seed_curve_data, by = c("geo", "country_name")) %>%
    mutate(
      estimate_to_cancel_aging = pmap(
        list(geo, target_oasr_cancel_aging, actual_rate, seed_curve),
        function(
          geo_code,
          target_oasr_value,
          actual_rate_value,
          seed_curve_value
        ) {
          estimate_required_rate_with_search(
            geo_code = geo_code,
            target_oasr = target_oasr_value,
            actual_rate = actual_rate_value,
            seed_curve = seed_curve_value,
            end_oasr_evaluator_by_geo = end_oasr_evaluator_by_geo,
            min_rate = search_min_rate,
            max_rate = search_max_rate,
            oasr_tolerance = search_oasr_tolerance,
            rate_tolerance = search_rate_tolerance,
            max_expansion_iterations = search_max_expansion_iterations,
            max_bisection_iterations = search_max_bisection_iterations
          )
        }
      ),
      estimate_for_50pct_mitigation = pmap(
        list(geo, target_oasr_50pct_mitigation, actual_rate, seed_curve),
        function(
          geo_code,
          target_oasr_value,
          actual_rate_value,
          seed_curve_value
        ) {
          estimate_required_rate_with_search(
            geo_code = geo_code,
            target_oasr = target_oasr_value,
            actual_rate = actual_rate_value,
            seed_curve = seed_curve_value,
            end_oasr_evaluator_by_geo = end_oasr_evaluator_by_geo,
            min_rate = search_min_rate,
            max_rate = search_max_rate,
            oasr_tolerance = search_oasr_tolerance,
            rate_tolerance = search_rate_tolerance,
            max_expansion_iterations = search_max_expansion_iterations,
            max_bisection_iterations = search_max_bisection_iterations
          )
        }
      ),
      required_rate_to_cancel_aging = map_dbl(
        estimate_to_cancel_aging,
        "required_rate"
      ),
      status_to_cancel_aging = map_chr(
        estimate_to_cancel_aging,
        "status"
      ),
      required_rate_for_50pct_mitigation = map_dbl(
        estimate_for_50pct_mitigation,
        "required_rate"
      ),
      status_for_50pct_mitigation = map_chr(
        estimate_for_50pct_mitigation,
        "status"
      )
    ) %>%
    select(
      geo,
      country_name,
      required_rate_to_cancel_aging,
      status_to_cancel_aging,
      required_rate_for_50pct_mitigation,
      status_for_50pct_mitigation
    )

  summary_base %>%
    left_join(
      required_search_data,
      by = c("geo", "country_name")
    ) %>%
    mutate(
      multiple_to_cancel_aging = if_else(
        !is.na(actual_rate) & abs(actual_rate) > 1e-12,
        required_rate_to_cancel_aging / actual_rate,
        NA_real_
      ),
      multiple_for_50pct_mitigation = if_else(
        !is.na(actual_rate) & abs(actual_rate) > 1e-12,
        required_rate_for_50pct_mitigation / actual_rate,
        NA_real_
      )
    )
}

# escape latex-sensitive characters in plain text
latex_escape <- function(text_value) {
  escaped_text <- if_else(
    is.na(text_value),
    "",
    as.character(text_value)
  )

  escaped_text <- gsub(
    "\\\\",
    "\\\\textbackslash{}",
    escaped_text
  )

  escaped_text <- gsub(
    "([%$#&_{}])",
    "\\\\\\1",
    escaped_text,
    perl = TRUE
  )

  escaped_text <- gsub(
    "~",
    "\\\\textasciitilde{}",
    escaped_text,
    fixed = TRUE
  )

  escaped_text <- gsub(
    "\\^",
    "\\\\textasciicircum{}",
    escaped_text,
    perl = TRUE
  )

  escaped_text
}

# parse comma-separated year strings into numeric vectors
parse_year_vector_from_text <- function(year_text) {
  if (
    is.na(year_text) ||
      nchar(trimws(year_text)) == 0 ||
      grepl("pooled", tolower(year_text))
  ) {
    return(numeric(0))
  }

  parsed_years <- suppressWarnings(
    as.numeric(
      trimws(
        unlist(
          strsplit(
            as.character(year_text),
            ",",
            fixed = TRUE
          )
        )
      )
    )
  )

  sort(unique(parsed_years[!is.na(parsed_years)]))
}

# count years from a comma-separated year string
count_years_from_text <- function(year_text) {
  length(parse_year_vector_from_text(year_text))
}

# format a start-end-count year window
format_rate_window <- function(year_start, year_end, year_count) {
  if (is.na(year_start) || is.na(year_end) || is.na(year_count)) {
    return("not available")
  }

  paste0(
    as.integer(year_start),
    "--",
    as.integer(year_end),
    " (",
    as.integer(year_count),
    "y)"
  )
}

# format profile year windows and profile source
format_profile_window <- function(year_text, profile_source) {
  profile_source_label <- format_source_label(profile_source)
  year_vector <- parse_year_vector_from_text(year_text)

  if (length(year_vector) == 0) {
    return(
      paste0(
        "pooled (",
        profile_source_label,
        ")"
      )
    )
  }

  paste0(
    min(year_vector),
    "--",
    max(year_vector),
    " (",
    length(year_vector),
    "y, ",
    profile_source_label,
    ")"
  )
}

# map raw source tags to reader-friendly labels
format_source_label <- function(source_value) {
  case_when(
    is.na(source_value) ~ "not available",
    source_value == "country_specific" ~ "country-specific",
    source_value == "european_pooled" ~ "european pooled",
    source_value == "uniform_fallback" ~ "uniform fallback",
    source_value == "country_specific_microdata_iran" ~ "country-specific (RP2020 IRAN)",
    source_value == "country_specific_microdata_balance" ~ "country-specific (RP2019-2020 cohort balance)",
    source_value == "eurostat_migr_pop4ctb" ~ "Eurostat migr_pop4ctb",
    source_value == "destatis_12411_0040_eurostat_profile_2021" ~ "Destatis nationality totals + Eurostat 2021 nativity age profile",
    source_value == "insee_rp2019_2020_microdata" ~ "INSEE RP2019-2020 microdata",
    TRUE ~ as.character(source_value)
  )
}

# build country-level notes when the general procedure cannot be applied exactly
build_country_deviation_notes <- function(
  geo,
  latest_historical_year,
  fertility_year,
  mortality_years_used,
  actual_rate_year_count_immigrant,
  actual_rate_year_count_non_immigrant,
  immigration_years_used_immigrant,
  immigration_years_used_non_immigrant,
  emigration_years_used_immigrant,
  emigration_years_used_non_immigrant,
  immigration_profile_source_immigrant,
  immigration_profile_source_non_immigrant,
  emigration_profile_source_immigrant,
  emigration_profile_source_non_immigrant,
  nativity_population_source
) {
  deviation_notes <- character()
  mortality_year_count <- count_years_from_text(mortality_years_used)
  immigration_profile_count_immigrant <- count_years_from_text(immigration_years_used_immigrant)
  immigration_profile_count_non_immigrant <- count_years_from_text(immigration_years_used_non_immigrant)
  emigration_profile_count_immigrant <- count_years_from_text(emigration_years_used_immigrant)
  emigration_profile_count_non_immigrant <- count_years_from_text(emigration_years_used_non_immigrant)

  if (!is.na(actual_rate_year_count_immigrant) && actual_rate_year_count_immigrant < 15) {
    deviation_notes <- c(
      deviation_notes,
      paste0(
        "immigrant net migration rate averaged over ",
        actual_rate_year_count_immigrant,
        " years instead of 15"
      )
    )
  }

  if (!is.na(actual_rate_year_count_non_immigrant) && actual_rate_year_count_non_immigrant < 15) {
    deviation_notes <- c(
      deviation_notes,
      paste0(
        "non-immigrant net migration rate averaged over ",
        actual_rate_year_count_non_immigrant,
        " years instead of 15"
      )
    )
  }

  if (!is.na(fertility_year) && !is.na(latest_historical_year) && fertility_year < latest_historical_year) {
    deviation_notes <- c(
      deviation_notes,
      paste0(
        "latest ASFR year available is ",
        fertility_year,
        " (historical series ends in ",
        latest_historical_year,
        ")"
      )
    )
  }

  if (mortality_year_count == 0) {
    deviation_notes <- c(
      deviation_notes,
      "no valid mortality year could be parsed"
    )
  }

  if (immigration_profile_count_immigrant < 10 || immigration_profile_source_immigrant != "country_specific") {
    deviation_notes <- c(
      deviation_notes,
      paste0(
        "immigrant immigration profile uses ",
        max(immigration_profile_count_immigrant, 0),
        " years with source ",
        immigration_profile_source_immigrant
      )
    )
  }

  if (immigration_profile_count_non_immigrant < 10 || immigration_profile_source_non_immigrant != "country_specific") {
    deviation_notes <- c(
      deviation_notes,
      paste0(
        "non-immigrant immigration profile uses ",
        max(immigration_profile_count_non_immigrant, 0),
        " years with source ",
        immigration_profile_source_non_immigrant
      )
    )
  }

  if (emigration_profile_count_immigrant < 10 || emigration_profile_source_immigrant != "country_specific") {
    deviation_notes <- c(
      deviation_notes,
      paste0(
        "immigrant emigration profile uses ",
        max(emigration_profile_count_immigrant, 0),
        " years with source ",
        emigration_profile_source_immigrant
      )
    )
  }

  if (emigration_profile_count_non_immigrant < 10 || emigration_profile_source_non_immigrant != "country_specific") {
    deviation_notes <- c(
      deviation_notes,
      paste0(
        "non-immigrant emigration profile uses ",
        max(emigration_profile_count_non_immigrant, 0),
        " years with source ",
        emigration_profile_source_non_immigrant
      )
    )
  }

  if (!is.na(nativity_population_source) && nativity_population_source != "eurostat_migr_pop4ctb") {
    deviation_notes <- c(
      deviation_notes,
      paste0(
        "nativity stock baseline uses alternative source: ",
        nativity_population_source
      )
    )
  }

  if (geo == "UK") {
    deviation_notes <- c(
      deviation_notes,
      "migration-rate calibration uses ONS British vs non-British flows as citizenship proxy for nativity"
    )
  }

  if (geo == "DE" && !is.na(nativity_population_source) && grepl("destatis", nativity_population_source)) {
    deviation_notes <- c(
      deviation_notes,
      "2020 nativity stock split uses Destatis nationality totals distributed with Eurostat nativity age profile"
    )
  }

  if (length(deviation_notes) == 0) {
    return("none")
  }

  paste(unique(deviation_notes), collapse = "; ")
}

# build one detailed latex subsection per country
build_country_detail_subsection <- function(country_row) {
  immigrant_rate_window <- format_rate_window(
    year_start = country_row$actual_rate_year_start_immigrant,
    year_end = country_row$actual_rate_year_end_immigrant,
    year_count = country_row$actual_rate_year_count_immigrant
  )

  non_immigrant_rate_window <- format_rate_window(
    year_start = country_row$actual_rate_year_start_non_immigrant,
    year_end = country_row$actual_rate_year_end_non_immigrant,
    year_count = country_row$actual_rate_year_count_non_immigrant
  )

  immigration_profile_window_immigrant <- format_profile_window(
    year_text = country_row$immigration_years_used_immigrant,
    profile_source = country_row$immigration_profile_source_immigrant
  )

  immigration_profile_window_non_immigrant <- format_profile_window(
    year_text = country_row$immigration_years_used_non_immigrant,
    profile_source = country_row$immigration_profile_source_non_immigrant
  )

  emigration_profile_window_immigrant <- format_profile_window(
    year_text = country_row$emigration_years_used_immigrant,
    profile_source = country_row$emigration_profile_source_immigrant
  )

  emigration_profile_window_non_immigrant <- format_profile_window(
    year_text = country_row$emigration_years_used_non_immigrant,
    profile_source = country_row$emigration_profile_source_non_immigrant
  )

  deviation_notes <- build_country_deviation_notes(
    geo = country_row$geo,
    latest_historical_year = country_row$latest_historical_year,
    fertility_year = country_row$fertility_year,
    mortality_years_used = country_row$mortality_years_used,
    actual_rate_year_count_immigrant = country_row$actual_rate_year_count_immigrant,
    actual_rate_year_count_non_immigrant = country_row$actual_rate_year_count_non_immigrant,
    immigration_years_used_immigrant = country_row$immigration_years_used_immigrant,
    immigration_years_used_non_immigrant = country_row$immigration_years_used_non_immigrant,
    emigration_years_used_immigrant = country_row$emigration_years_used_immigrant,
    emigration_years_used_non_immigrant = country_row$emigration_years_used_non_immigrant,
    immigration_profile_source_immigrant = country_row$immigration_profile_source_immigrant,
    immigration_profile_source_non_immigrant = country_row$immigration_profile_source_non_immigrant,
    emigration_profile_source_immigrant = country_row$emigration_profile_source_immigrant,
    emigration_profile_source_non_immigrant = country_row$emigration_profile_source_non_immigrant,
    nativity_population_source = country_row$nativity_population_source
  )

  detail_lines <- c(
    paste0(
      "\\subsection*{",
      latex_escape(country_row$country_name),
      " (",
      latex_escape(country_row$geo),
      ")}"
    ),
    "\\begin{itemize}",
    paste0(
      "\\item \\textbf{model variant:} ",
      latex_escape(country_row$model_variant)
    ),
    paste0(
      "\\item \\textbf{baseline and historical coverage:} latest historical year = ",
      latex_escape(as.character(country_row$latest_historical_year)),
      ", baseline year = ",
      latex_escape(as.character(country_row$baseline_year)),
      ", projection starts in ",
      latex_escape(as.character(country_row$projection_start_year))
    ),
    paste0(
      "\\item \\textbf{fertility and mortality parameters:} ASFR year = ",
      latex_escape(as.character(country_row$fertility_year)),
      "; mortality year(s) used = ",
      latex_escape(as.character(country_row$mortality_years_used))
    ),
    paste0(
      "\\item \\textbf{net migration calibration windows:} immigrant net rate = ",
      latex_escape(immigrant_rate_window),
      "; non-immigrant net rate = ",
      latex_escape(non_immigrant_rate_window)
    ),
    paste0(
      "\\item \\textbf{migration profile windows and sources:} immigration profiles --- FOR: ",
      latex_escape(immigration_profile_window_immigrant),
      ", NAT: ",
      latex_escape(immigration_profile_window_non_immigrant),
      "; emigration profiles --- FOR: ",
      latex_escape(emigration_profile_window_immigrant),
      ", NAT: ",
      latex_escape(emigration_profile_window_non_immigrant)
    ),
    paste0(
      "\\item \\textbf{nativity stock baseline source:} ",
      latex_escape(format_source_label(country_row$nativity_population_source))
    ),
    paste0(
      "\\item \\textbf{deviation from the general procedure:} ",
      latex_escape(deviation_notes)
    ),
    "\\end{itemize}"
  )

  detail_lines
}

# generate a latex pdf documenting parameter and baseline estimation details
build_model_parameter_documentation_pdf <- function(
  europe_metadata,
  france_metadata,
  output_tex_path,
  output_pdf_path
) {
  combined_metadata <- europe_metadata %>%
    mutate(model_variant = "EU/UK Eurostat model") %>%
    bind_rows(
      france_metadata %>%
        mutate(model_variant = "France microdata model")
    ) %>%
    arrange(country_name)

  country_method_table <- combined_metadata %>%
    mutate(
      mortality_year_display = if_else(
        is.na(mortality_years_used) | mortality_years_used == "",
        "not available",
        mortality_years_used
      ),
      immigrant_rate_window = pmap_chr(
        list(
          actual_rate_year_start_immigrant,
          actual_rate_year_end_immigrant,
          actual_rate_year_count_immigrant
        ),
        format_rate_window
      ),
      non_immigrant_rate_window = pmap_chr(
        list(
          actual_rate_year_start_non_immigrant,
          actual_rate_year_end_non_immigrant,
          actual_rate_year_count_non_immigrant
        ),
        format_rate_window
      ),
      immigration_profile_window = paste0(
        "FOR ",
        pmap_chr(
          list(
            immigration_years_used_immigrant,
            immigration_profile_source_immigrant
          ),
          format_profile_window
        ),
        "; NAT ",
        pmap_chr(
          list(
            immigration_years_used_non_immigrant,
            immigration_profile_source_non_immigrant
          ),
          format_profile_window
        )
      ),
      emigration_profile_window = paste0(
        "FOR ",
        pmap_chr(
          list(
            emigration_years_used_immigrant,
            emigration_profile_source_immigrant
          ),
          format_profile_window
        ),
        "; NAT ",
        pmap_chr(
          list(
            emigration_years_used_non_immigrant,
            emigration_profile_source_non_immigrant
          ),
          format_profile_window
        )
      ),
      nativity_source_label = format_source_label(nativity_population_source)
    )

  country_table_rows <- country_method_table %>%
    transmute(
      row_text = paste0(
        latex_escape(country_name), " & ",
        latex_escape(model_variant), " & ",
        latex_escape(as.character(fertility_year)), " & ",
        latex_escape(mortality_year_display), " & ",
        latex_escape(immigrant_rate_window), " & ",
        latex_escape(non_immigrant_rate_window), " & ",
        latex_escape(immigration_profile_window), " & ",
        latex_escape(emigration_profile_window), " & ",
        latex_escape(nativity_source_label),
        " \\\\"
      )
    ) %>%
    pull(row_text)

  country_detail_sections <- country_method_table %>%
    split(.$country_name) %>%
    map(build_country_detail_subsection) %>%
    unlist(use.names = FALSE)

  latex_document <- c(
    "\\documentclass[11pt]{article}",
    "\\usepackage[margin=1in]{geometry}",
    "\\usepackage[T1]{fontenc}",
    "\\usepackage[utf8]{inputenc}",
    "\\usepackage{lmodern}",
    "\\usepackage{booktabs}",
    "\\usepackage{longtable}",
    "\\usepackage{array}",
    "\\usepackage{hyperref}",
    "\\usepackage{pdflscape}",
    "\\usepackage{ragged2e}",
    "\\setlength{\\parindent}{0pt}",
    "\\setlength{\\parskip}{0.6em}",
    "\\setlength{\\LTleft}{0pt}",
    "\\setlength{\\LTright}{0pt}",
    "\\begin{document}",
    "\\title{Parameter and Initial-condition Estimation for the OASR Projection Models}",
    "\\author{Philippe Lemoine (@phl43)}",
    paste0(
      "\\date{Generated on ",
      format(Sys.Date(), "%Y-%m-%d"),
      "}"
    ),
    "\\maketitle",
    "\\section*{General estimation procedure}",
    "This document records exactly how each parameter and initial condition is estimated in the current version of the project.",
    "Two model variants are covered: the multi-country Eurostat model (EU countries + UK, with Ireland excluded in the current run) and the France-only microdata model.",
    "\\subsection*{Core definitions and simulation setup}",
    "\\begin{itemize}",
    "\\item \\textbf{Outcome:} old-age support ratio (OASR), defined as population aged 15--64 divided by population aged 65+.",
    "\\item \\textbf{Baseline year:} 2020 for most countries; UK uses 2019 as historical endpoint and starts projection in 2020.",
    "\\item \\textbf{Projection horizon:} annual steps up to 2050 with fixed demographic parameters.",
    "\\item \\textbf{Migration scenario design:} immigrant net migration rate is varied; non-immigrant net migration rate is fixed at its country-specific historical average.",
    "\\end{itemize}",
    "\\subsection*{Parameter estimation rules in the current run}",
    "\\begin{enumerate}",
    "\\item \\textbf{Historical OASR and total population vectors:} from Eurostat \\texttt{demo\\_pjanbroad} and \\texttt{demo\\_pjan} for the multi-country model; from INED/INSEE historical series and RP microdata for France.",
    "\\item \\textbf{Nativity split of baseline population:} from Eurostat \\texttt{migr\\_pop4ctb} where available; if missing, an official citizenship source can be used as proxy with explicit documentation.",
    "\\item \\textbf{Fertility (ASFR):} latest available single year only; no multi-year averaging.",
    "\\item \\textbf{Mortality rates:} latest available single year only in the multi-country model; France uses the currently coded national mortality input from \\texttt{morta\\_niv}.",
    "\\item \\textbf{Net migration rates:} annual nativity-specific net rates are computed year-by-year as (entries - exits) / total population, then averaged over the latest 15 available years (or fewer if unavailable) for both immigrants and non-immigrants.",
    "\\item \\textbf{Migration age-sex-nativity profiles:} immigration and emigration profiles each use the latest 10 available years (or fewer). If unavailable, pooled or fallback profiles are used and recorded.",
    "\\item \\textbf{Nativity vs citizenship:} when nativity is unavailable, citizenship-based official sources are used as proxy and explicitly flagged in country notes.",
    "\\end{enumerate}",
    "\\section*{Country-level years and sources used in this run}",
    "\\begin{landscape}",
    "\\scriptsize",
    "\\begin{longtable}{>{\\RaggedRight\\arraybackslash}p{2.4cm}>{\\RaggedRight\\arraybackslash}p{2.0cm}>{\\RaggedRight\\arraybackslash}p{0.9cm}>{\\RaggedRight\\arraybackslash}p{1.1cm}>{\\RaggedRight\\arraybackslash}p{1.8cm}>{\\RaggedRight\\arraybackslash}p{1.8cm}>{\\RaggedRight\\arraybackslash}p{3.0cm}>{\\RaggedRight\\arraybackslash}p{3.0cm}>{\\RaggedRight\\arraybackslash}p{4.0cm}}",
    "\\toprule",
    "Country & Model & ASFR year & Mortality & Immigrant net-rate window & Non-immigrant net-rate window & Immigration profile window & Emigration profile window & Nativity stock source \\\\",
    "\\midrule",
    "\\endfirsthead",
    "\\toprule",
    "Country & Model & ASFR year & Mortality & Immigrant net-rate window & Non-immigrant net-rate window & Immigration profile window & Emigration profile window & Nativity stock source \\\\",
    "\\midrule",
    "\\endhead",
    country_table_rows,
    "\\bottomrule",
    "\\end{longtable}",
    "\\normalsize",
    "\\end{landscape}",
    "\\section*{Country-by-country implementation details and deviations}",
    "Each subsection below explains how the implemented procedure differs from the general target rules because of data availability or model-design differences.",
    country_detail_sections,
    "\\end{document}"
  )

  latex_document <- latex_document[latex_document != ""]
  writeLines(latex_document, con = output_tex_path)

  pdflatex_path <- Sys.which("pdflatex")

  if (nzchar(pdflatex_path)) {
    compile_output <- system2(
      command = pdflatex_path,
      args = c(
        "-interaction=nonstopmode",
        "-halt-on-error",
        output_tex_path
      ),
      stdout = TRUE,
      stderr = TRUE
    )

    compile_status <- attr(compile_output, "status")

    if (is.null(compile_status)) {
      compile_status <- 0
    }

    if (compile_status != 0) {
      stop(
        paste(
          "latex compilation failed:",
          paste(tail(compile_output, 20), collapse = "\n")
        )
      )
    }
  } else if (requireNamespace("tinytex", quietly = TRUE)) {
    tinytex::latexmk(
      file = output_tex_path,
      clean = TRUE
    )
  } else {
    stop(
      "could not compile latex documentation because pdflatex and tinytex are unavailable"
    )
  }

  if (!file.exists(output_pdf_path)) {
    stop(
      paste(
        "expected pdf output was not created:",
        output_pdf_path
      )
    )
  }

  walk(
    c("aux", "log", "out"),
    function(file_extension) {
      aux_file_path <- sub(
        pattern = "\\.tex$",
        replacement = paste0(".", file_extension),
        x = output_tex_path
      )

      if (file.exists(aux_file_path)) {
        unlink(aux_file_path)
      }
    }
  )
}

# ##############################################################################
# ########################### SOURCE MODEL SCRIPTS #############################
# ##############################################################################

# clear previous outputs before running the workflow
clean_results_directory(orchestrator_results_dir)

# source the france model in an isolated environment
france_env <- new.env(parent = globalenv())
source(france_model_script, local = france_env)

# source the eurostat model in an isolated environment
europe_env <- new.env(parent = globalenv())
source(europe_model_script, local = europe_env)

# ##############################################################################
# ############################ FRANCE DELIVERABLES #############################
# ##############################################################################

# compute the france actual immigrant net migration rate on the last 15 years
france_actual_rate_summary <- compute_actual_rate_last_n_years(
  data = france_env$migration_rate_series,
  year_col = "year",
  rate_col = "net_migration_rate_immigrant",
  lookback_years = actual_rate_lookback_years
)

# compute the france actual non-immigrant net migration rate on the last 15 years
france_non_immigrant_rate_summary <- compute_actual_rate_last_n_years(
  data = france_env$migration_rate_series,
  year_col = "year",
  rate_col = "net_migration_rate_non_immigrant",
  lookback_years = actual_rate_lookback_years
)

france_actual_rate <- france_actual_rate_summary$actual_rate

# create the historical france oasr chart from first available year to 2019
france_historical_data <- france_env$historical_oasr %>%
  filter(year <= historical_end_year_france) %>%
  arrange(year)

france_historical_title_fr <- "Ratio de soutien des personnes âgées en France"

write_chart_data_csv(
  data = france_historical_data,
  chart_title = france_historical_title_fr
)

france_historical_plot_fr <- ggplot(
  france_historical_data,
  aes(
    x = year,
    y = support_ratio
  )
) +
  geom_line(
    linewidth = 1,
    color = "steelblue"
  ) +
  theme_bw() +
  ggtitle(
    france_historical_title_fr
  ) +
  xlab("Année") +
  ylab("Ratio de soutien des personnes âgées en France") +
  scale_x_continuous(
    breaks = scales::pretty_breaks(n = 12)
  ) +
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 90, vjust = 0.5),
    legend.title = element_text(hjust = 0.5)
  ) +
  labs(
    caption = "Source : INED/INSEE - Graphique : Philippe Lemoine (@phl43) pour Hexagone (@Hexagone_org)"
  )

ggsave(
  filename = france_historical_chart_path,
  plot = france_historical_plot_fr,
  width = 14,
  height = 8,
  limitsize = FALSE
)

france_historical_plot_en <- ggplot(
  france_historical_data,
  aes(
    x = year,
    y = support_ratio
  )
) +
  geom_line(
    linewidth = 1,
    color = "steelblue"
  ) +
  theme_bw() +
  ggtitle(
    "Old-age support ratio in France"
  ) +
  xlab("Year") +
  ylab("Old-age support ratio") +
  scale_x_continuous(
    breaks = scales::pretty_breaks(n = 12)
  ) +
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 90, vjust = 0.5),
    legend.title = element_text(hjust = 0.5)
  ) +
  labs(
    caption = "Source: INED/INSEE - Chart by Philippe Lemoine (@phl43) for Hexagone (@Hexagone_org)"
  )

ggsave(
  filename = france_historical_chart_path_en,
  plot = france_historical_plot_en,
  width = 14,
  height = 8,
  limitsize = FALSE
)

# build a france projection at the current immigrant net migration rate
france_current_projection <- france_env$project_support_ratio_time_series(
  net_migration_rate_immigrant = france_actual_rate,
  net_migration_rate_non_immigrant = france_env$avg_net_migration_rate_non_immigrant,
  pop_native_m = france_env$pop_native_m,
  pop_native_f = france_env$pop_native_f,
  pop_imm_m = france_env$pop_imm_m,
  pop_imm_f = france_env$pop_imm_f,
  asfr_native = france_env$asfr_native,
  asfr_imm = france_env$asfr_immigrant,
  mort_m = france_env$mort_m,
  mort_f = france_env$mort_f,
  inflow_profile_imm_m = france_env$inflow_profile_imm_m,
  inflow_profile_imm_f = france_env$inflow_profile_imm_f,
  outflow_profile_imm_m = france_env$outflow_profile_imm_m,
  outflow_profile_imm_f = france_env$outflow_profile_imm_f,
  inflow_profile_non_m = france_env$inflow_profile_non_m,
  inflow_profile_non_f = france_env$inflow_profile_non_f,
  outflow_profile_non_m = france_env$outflow_profile_non_m,
  outflow_profile_non_f = france_env$outflow_profile_non_f,
  gross_rate_immigrant = france_env$gross_rate_immigrant,
  gross_rate_non_immigrant = france_env$gross_rate_non_immigrant,
  rate_native = france_env$employment_rates_oasr$rate_native,
  rate_immigrant = france_env$employment_rates_oasr$rate_immigrant,
  ratio_native = france_env$wage_ratios_oasr$ratio_native,
  ratio_immigrant = france_env$wage_ratios_oasr$ratio_immigrant,
  start_year = france_env$start_year,
  end_year = france_env$end_year,
  sex_ratio_at_birth = france_env$sex_ratio_at_birth
)

france_historical_with_baseline_data <- france_historical_data %>%
  bind_rows(
    france_current_projection %>%
      filter(year == baseline_year_france) %>%
      select(year, support_ratio)
  ) %>%
  arrange(year) %>%
  distinct(year, .keep_all = TRUE)

france_historical_projection_current_title_fr <- paste0(
  "Ratio de soutien des personnes âgées en France ",
  "(incluant une projection au taux d'immigration actuel)"
)

france_historical_with_projection_csv <- france_historical_with_baseline_data %>%
  mutate(
    series = "historique"
  ) %>%
  bind_rows(
    france_current_projection %>%
      filter(year >= projection_start_year_france) %>%
      mutate(series = "projection_taux_actuel") %>%
      select(year, support_ratio, series)
  ) %>%
  arrange(year, series)

write_chart_data_csv(
  data = france_historical_with_projection_csv,
  chart_title = france_historical_projection_current_title_fr
)

france_historical_with_projection_plot_fr <- ggplot() +
  geom_line(
    data = france_historical_with_baseline_data,
    aes(
      x = year,
      y = support_ratio
    ),
    linewidth = 1,
    color = "steelblue"
  ) +
  geom_line(
    data = france_current_projection %>%
      filter(year >= projection_start_year_france),
    aes(
      x = year,
      y = support_ratio
    ),
    linewidth = 1,
    color = "steelblue",
    linetype = "dashed"
  ) +
  geom_vline(
    xintercept = projection_start_year_france - 1,
    linetype = "dashed",
    color = "grey40"
  ) +
  theme_bw() +
  ggtitle(
    france_historical_projection_current_title_fr
  ) +
  xlab("Année") +
  ylab("Ratio de soutien des personnes âgées en France") +
  scale_x_continuous(
    breaks = scales::pretty_breaks(n = 12)
  ) +
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 90, vjust = 0.5),
    legend.title = element_text(hjust = 0.5)
  ) +
  labs(
    caption = "Source : INED/INSEE - Graphique : Philippe Lemoine (@phl43) pour Hexagone (@Hexagone_org)"
  )

ggsave(
  filename = france_historical_projection_current_chart_path,
  plot = france_historical_with_projection_plot_fr,
  width = 14,
  height = 8,
  limitsize = FALSE
)

france_historical_with_projection_plot_en <- ggplot() +
  geom_line(
    data = france_historical_with_baseline_data,
    aes(
      x = year,
      y = support_ratio
    ),
    linewidth = 1,
    color = "steelblue"
  ) +
  geom_line(
    data = france_current_projection %>%
      filter(year >= projection_start_year_france),
    aes(
      x = year,
      y = support_ratio
    ),
    linewidth = 1,
    color = "steelblue",
    linetype = "dashed"
  ) +
  geom_vline(
    xintercept = projection_start_year_france - 1,
    linetype = "dashed",
    color = "grey40"
  ) +
  theme_bw() +
  ggtitle(
    "Old-age support ratio in France (including projection at current immigration rate)"
  ) +
  xlab("Year") +
  ylab("Old-age support ratio") +
  scale_x_continuous(
    breaks = scales::pretty_breaks(n = 12)
  ) +
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 90, vjust = 0.5),
    legend.title = element_text(hjust = 0.5)
  ) +
  labs(
    caption = "Source: INED/INSEE - Chart by Philippe Lemoine (@phl43) for Hexagone (@Hexagone_org)"
  )

ggsave(
  filename = france_historical_projection_current_chart_path_en,
  plot = france_historical_with_projection_plot_en,
  width = 14,
  height = 8,
  limitsize = FALSE
)

# run france projections directly on the chart migration grid
france_chart_rates <- build_scenario_grid_with_highlight(
  base_rates = chart_rate_grid,
  highlighted_rate = france_actual_rate
)

set.seed(123)
france_projection_chart <- run_france_projection_grid(
  france_env = france_env,
  scenario_rates = france_chart_rates
)

france_projection_subset <- france_projection_chart %>%
  filter(year >= projection_start_year_france)

france_historical_expanded <- crossing(
  net_migration_rate_immigrant = france_chart_rates,
  france_historical_with_baseline_data
) %>%
  mutate(
    net_migration_rate_non_immigrant = france_env$avg_net_migration_rate_non_immigrant,
    net_migration_rate_global = france_env$convert_immigrant_to_global_net_migration_rate(
      net_migration_rate_immigrant
    )
  ) %>%
  select(
    net_migration_rate_immigrant,
    net_migration_rate_non_immigrant,
    net_migration_rate_global,
    year,
    support_ratio
  )

france_projection_subset_combined <- france_historical_expanded %>%
  bind_rows(france_projection_subset) %>%
  arrange(net_migration_rate_immigrant, year)

france_projection_title_fr <- paste0(
  "France : historique et projections du ratio de soutien démographique ",
  "selon le scénario de migration nette des immigrés"
)

write_chart_data_csv(
  data = france_projection_subset_combined %>%
    mutate(
      highlighted_scenario = abs(net_migration_rate_immigrant - france_actual_rate) < 1e-12,
      series = if_else(
        year <= baseline_year_france,
        "historique_et_base",
        "projection"
      )
    ),
  chart_title = france_projection_title_fr
)

france_projection_plot_fr <- plot_rate_time_series_fr(
  data = france_projection_subset_combined,
  value_col = "support_ratio",
  plot_title = france_projection_title_fr,
  y_label = "Ratio de soutien démographique (15-64 / 65+)",
  start_year = min(france_historical_with_baseline_data$year, na.rm = TRUE),
  end_year = end_projection_year,
  highlighted_rate = france_actual_rate
) +
  geom_vline(
    xintercept = projection_start_year_france - 1,
    linetype = "dashed",
    color = "grey40"
  ) +
  labs(
    caption = paste0(
      "Source : INSEE (RP2019-2020, morta_niv, IP2050, demo-pop-france, fm_dod_struct_pop.4) - Graphique : Philippe Lemoine (@phl43)\n",
      "note : le scénario mis en évidence utilise la moyenne du taux de migration nette des immigrés sur les ",
      france_actual_rate_summary$year_count,
      " dernières années disponibles (",
      france_actual_rate_summary$year_start,
      "-",
      france_actual_rate_summary$year_end,
      ")"
    )
  )

ggsave(
  filename = france_projection_chart_path,
  plot = france_projection_plot_fr,
  width = 18,
  height = 12,
  dpi = 300,
  limitsize = FALSE
)

france_projection_plot_en <- france_env$plot_rate_time_series(
  data = france_projection_subset_combined,
  value_col = "support_ratio",
  plot_title = "France OASR history and projections by immigrant net migration scenario",
  y_label = "Old-age support ratio (15-64 / 65+)",
  start_year = min(france_historical_with_baseline_data$year, na.rm = TRUE),
  end_year = end_projection_year,
  highlighted_rate = france_actual_rate
) +
  geom_vline(
    xintercept = projection_start_year_france - 1,
    linetype = "dashed",
    color = "grey40"
  ) +
  labs(
    caption = paste0(
      "Source: INSEE (RP2019-2020, morta_niv, IP2050, demo-pop-france, fm_dod_struct_pop.4) - Chart by Philippe Lemoine (@phl43)\n",
      "note: highlighted scenario uses the average immigrant net migration rate over the last ",
      france_actual_rate_summary$year_count,
      " available years (",
      france_actual_rate_summary$year_start,
      "-",
      france_actual_rate_summary$year_end,
      ")"
    )
  )

ggsave(
  filename = france_projection_chart_path_en,
  plot = france_projection_plot_en,
  width = 18,
  height = 12,
  dpi = 300,
  limitsize = FALSE
)

# rerun france employed projections on the chart grid with highlighted actual rate
france_chart_rates_employed <- build_scenario_grid_with_highlight(
  base_rates = chart_rate_grid,
  highlighted_rate = france_actual_rate
)

set.seed(123)
france_projection_employed_subset <- run_france_projection_grid(
  france_env = france_env,
  scenario_rates = france_chart_rates_employed,
  employment_rates = france_env$employment_rates_employed,
  wage_ratios = france_env$wage_ratios_employed
)

# compute replacement and contribution rates from employed support-ratio projections
france_replacement_rate_series <- france_projection_employed_subset %>%
  mutate(
    replacement_rate = support_ratio / (1 / france_env$tau_calibration - 1)
  )

france_replacement_rate_calibration_by_migration <- france_replacement_rate_series %>%
  filter(year == france_env$calibration_year) %>%
  transmute(
    net_migration_rate_immigrant,
    replacement_rate_calibration = replacement_rate
  ) %>%
  ungroup()

france_contribution_rate_series <- france_projection_employed_subset %>%
  left_join(
    france_replacement_rate_calibration_by_migration,
    by = "net_migration_rate_immigrant"
  ) %>%
  mutate(
    contribution_rate = 1 / ((support_ratio / replacement_rate_calibration) + 1)
  ) %>%
  select(-replacement_rate_calibration)

france_contribution_title_fr <- "Taux de cotisation en fonction du taux d'immigration nette des immigrés"

write_chart_data_csv(
  data = france_contribution_rate_series %>%
    mutate(
      highlighted_scenario = abs(net_migration_rate_immigrant - france_actual_rate) < 1e-12
    ),
  chart_title = france_contribution_title_fr
)

# create the france contribution-rate chart across migration scenarios
france_contribution_plot_fr <- plot_rate_time_series_fr(
  data = france_contribution_rate_series,
  value_col = "contribution_rate",
  plot_title = france_contribution_title_fr,
  y_label = "Taux de cotisation (τ)",
  start_year = france_env$start_year,
  end_year = end_projection_year,
  highlighted_rate = france_actual_rate
) +
  scale_y_continuous(labels = format_percent_fr) +
  labs(
    caption = paste0(
      "Source : INSEE (RP2019-2020, morta_niv, IP2050, demo-pop-france, fm_dod_struct_pop.4) - Graphique : Philippe Lemoine (@phl43)\n",
      "note : le scénario mis en évidence utilise la moyenne du taux de migration nette des immigrés sur les ",
      france_actual_rate_summary$year_count,
      " dernières années disponibles (",
      france_actual_rate_summary$year_start,
      "-",
      france_actual_rate_summary$year_end,
      ")"
    )
  )

ggsave(
  filename = france_contribution_chart_path,
  plot = france_contribution_plot_fr,
  width = 18,
  height = 12,
  dpi = 300,
  limitsize = FALSE
)

france_contribution_plot_en <- france_env$plot_rate_time_series(
  data = france_contribution_rate_series,
  value_col = "contribution_rate",
  plot_title = "Contribution rate as a function of immigrant net migration rates",
  y_label = "Contribution rate (τ)",
  start_year = france_env$start_year,
  end_year = end_projection_year,
  highlighted_rate = france_actual_rate
) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    caption = paste0(
      "Source: INSEE (RP2019-2020, morta_niv, IP2050, demo-pop-france, fm_dod_struct_pop.4) - Chart by Philippe Lemoine (@phl43)\n",
      "note: highlighted scenario uses the average immigrant net migration rate over the last ",
      france_actual_rate_summary$year_count,
      " available years (",
      france_actual_rate_summary$year_start,
      "-",
      france_actual_rate_summary$year_end,
      ")"
    )
  )

ggsave(
  filename = france_contribution_chart_path_en,
  plot = france_contribution_plot_en,
  width = 18,
  height = 12,
  dpi = 300,
  limitsize = FALSE
)

# create the france replacement-rate chart across migration scenarios
france_replacement_title_fr <- "Taux de remplacement net en fonction du taux d'immigration nette des immigrés"

write_chart_data_csv(
  data = france_replacement_rate_series %>%
    mutate(
      highlighted_scenario = abs(net_migration_rate_immigrant - france_actual_rate) < 1e-12
    ),
  chart_title = france_replacement_title_fr
)

france_replacement_plot_fr <- plot_rate_time_series_fr(
  data = france_replacement_rate_series,
  value_col = "replacement_rate",
  plot_title = france_replacement_title_fr,
  y_label = "Taux de remplacement net (ρ)",
  start_year = france_env$start_year,
  end_year = end_projection_year,
  highlighted_rate = france_actual_rate
) +
  scale_y_continuous(labels = format_percent_fr) +
  labs(
    caption = paste0(
      "Source : INSEE (RP2019-2020, morta_niv, IP2050, demo-pop-france, fm_dod_struct_pop.4) - Graphique : Philippe Lemoine (@phl43)\n",
      "note : le scénario mis en évidence utilise la moyenne du taux de migration nette des immigrés sur les ",
      france_actual_rate_summary$year_count,
      " dernières années disponibles (",
      france_actual_rate_summary$year_start,
      "-",
      france_actual_rate_summary$year_end,
      ")"
    )
  )

ggsave(
  filename = france_replacement_chart_path,
  plot = france_replacement_plot_fr,
  width = 18,
  height = 12,
  dpi = 300,
  limitsize = FALSE
)

france_replacement_plot_en <- france_env$plot_rate_time_series(
  data = france_replacement_rate_series,
  value_col = "replacement_rate",
  plot_title = "Net replacement rate as a function of immigrant net migration rates",
  y_label = "Net replacement rate (ρ)",
  start_year = france_env$start_year,
  end_year = end_projection_year,
  highlighted_rate = france_actual_rate
) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    caption = paste0(
      "Source: INSEE (RP2019-2020, morta_niv, IP2050, demo-pop-france, fm_dod_struct_pop.4) - Chart by Philippe Lemoine (@phl43)\n",
      "note: highlighted scenario uses the average immigrant net migration rate over the last ",
      france_actual_rate_summary$year_count,
      " available years (",
      france_actual_rate_summary$year_start,
      "-",
      france_actual_rate_summary$year_end,
      ")"
    )
  )

ggsave(
  filename = france_replacement_chart_path_en,
  plot = france_replacement_plot_en,
  width = 18,
  height = 12,
  dpi = 300,
  limitsize = FALSE
)

# compute france required rates and multiples with iterative search
france_curve_2050 <- france_projection_chart %>%
  filter(year == end_projection_year) %>%
  transmute(
    rate = net_migration_rate_immigrant,
    oasr = support_ratio
  )

france_oasr_reference <- france_projection_chart %>%
  filter(year == reference_year) %>%
  summarize(oasr_reference = first(support_ratio))

france_oasr_zero <- france_curve_2050 %>%
  filter(abs(rate) < 1e-12) %>%
  summarize(oasr_zero = first(oasr))

france_target_cancel <- france_oasr_reference$oasr_reference

france_aging_measure_zero <- if_else(
  !is.na(france_oasr_reference$oasr_reference) & !is.na(france_oasr_zero$oasr_zero),
  france_oasr_reference$oasr_reference - france_oasr_zero$oasr_zero,
  NA_real_
)

france_target_aging_measure_cancel <- if_else(
  !is.na(france_aging_measure_zero),
  0,
  NA_real_
)

france_target_aging_measure_half <- if_else(
  !is.na(france_aging_measure_zero),
  0.5 * france_aging_measure_zero,
  NA_real_
)

france_target_half <- if_else(
  !is.na(france_target_aging_measure_half),
  france_oasr_reference$oasr_reference - france_target_aging_measure_half,
  NA_real_
)

france_end_oasr_evaluator_by_geo <- list(
  FR = build_france_end_oasr_evaluator(
    france_env = france_env,
    end_year = end_projection_year
  )
)

france_estimate_cancel <- estimate_required_rate_with_search(
  geo_code = "FR",
  target_oasr = france_target_cancel,
  actual_rate = france_actual_rate,
  seed_curve = france_curve_2050,
  end_oasr_evaluator_by_geo = france_end_oasr_evaluator_by_geo,
  min_rate = 0,
  max_rate = search_max_rate,
  oasr_tolerance = search_oasr_tolerance,
  rate_tolerance = search_rate_tolerance,
  max_expansion_iterations = search_max_expansion_iterations,
  max_bisection_iterations = search_max_bisection_iterations
)

france_estimate_half <- estimate_required_rate_with_search(
  geo_code = "FR",
  target_oasr = france_target_half,
  actual_rate = france_actual_rate,
  seed_curve = france_curve_2050,
  end_oasr_evaluator_by_geo = france_end_oasr_evaluator_by_geo,
  min_rate = 0,
  max_rate = search_max_rate,
  oasr_tolerance = search_oasr_tolerance,
  rate_tolerance = search_rate_tolerance,
  max_expansion_iterations = search_max_expansion_iterations,
  max_bisection_iterations = search_max_bisection_iterations
)

france_required_summary <- tibble(
  geo = "FR",
  country_name = "France",
  rate_definition = "immigrant_net_migration_rate",
  actual_rate = france_actual_rate,
  actual_rate_year_start = france_actual_rate_summary$year_start,
  actual_rate_year_end = france_actual_rate_summary$year_end,
  actual_rate_year_count = france_actual_rate_summary$year_count,
  oasr_reference = france_oasr_reference$oasr_reference,
  oasr_zero = france_oasr_zero$oasr_zero,
  aging_measure_zero = france_aging_measure_zero,
  target_aging_measure_cancel_mitigation = france_target_aging_measure_cancel,
  target_aging_measure_50pct_mitigation = france_target_aging_measure_half,
  target_oasr_cancel_aging = france_target_cancel,
  target_oasr_50pct_mitigation = france_target_half,
  required_rate_to_cancel_aging = france_estimate_cancel$required_rate,
  status_to_cancel_aging = france_estimate_cancel$status,
  required_rate_for_50pct_mitigation = france_estimate_half$required_rate,
  status_for_50pct_mitigation = france_estimate_half$status,
  multiple_to_cancel_aging = france_estimate_cancel$required_rate / france_actual_rate,
  multiple_for_50pct_mitigation = france_estimate_half$required_rate / france_actual_rate
)

write_csv(
  france_required_summary,
  france_required_summary_path
)

# ##############################################################################
# ############################ EUROPE DELIVERABLES #############################
# ##############################################################################

# use eurostat nativity-specific migration rates prepared in the sourced script
europe_country_rows <- europe_env$included_countries

# run eurostat projections on the dense migration grid for all countries
set.seed(123)

europe_country_results_large <- map(
  .x = split(europe_country_rows, seq_len(nrow(europe_country_rows))),
  .f = function(country_row) {
    europe_env$run_country_projection(
      country_row = country_row,
      historical_oasr = europe_env$historical_oasr,
      population_data = europe_env$population_age_sex,
      nativity_population_data = europe_env$population_nativity_age_sex,
      fertility_data = europe_env$fertility_age_specific,
      mortality_data = europe_env$mortality_deaths,
      immigration_data = europe_env$immigration_by_age_sex,
      emigration_data = europe_env$emigration_by_age_sex,
      pooled_migration_profiles = europe_env$pooled_migration_profiles,
      net_migration_rates = chart_rate_grid,
      max_age = europe_env$max_age,
      end_projection_year = end_projection_year,
      sex_ratio_at_birth = europe_env$sex_ratio_at_birth
    )
  }
)

# combine eurostat projection and metadata outputs
europe_projection_large <- europe_country_results_large %>%
  map("projection") %>%
  bind_rows()

europe_metadata <- europe_country_results_large %>%
  map("metadata") %>%
  bind_rows() %>%
  arrange(country_name)

europe_simulation_inputs_by_geo <- europe_country_results_large %>%
  map("simulation_inputs")

names(europe_simulation_inputs_by_geo) <- europe_country_results_large %>%
  map_chr(
    ~ .x$metadata$geo
  )

europe_end_oasr_evaluator_by_geo <- europe_simulation_inputs_by_geo %>%
  map(
    ~ build_europe_end_oasr_evaluator(
      europe_env = europe_env,
      simulation_inputs = .x,
      end_year = end_projection_year
    )
  )

france_method_metadata <- tibble(
  geo = "FR",
  country_name = "France",
  latest_historical_year = max(france_historical_data$year, na.rm = TRUE),
  baseline_year = baseline_year_france,
  projection_start_year = projection_start_year_france,
  fertility_year = baseline_year_france,
  mortality_years_used = "2020, 2021, 2022, 2023, 2024",
  actual_rate_year_start_immigrant = france_actual_rate_summary$year_start,
  actual_rate_year_end_immigrant = france_actual_rate_summary$year_end,
  actual_rate_year_count_immigrant = france_actual_rate_summary$year_count,
  actual_rate_year_start_non_immigrant = france_non_immigrant_rate_summary$year_start,
  actual_rate_year_end_non_immigrant = france_non_immigrant_rate_summary$year_end,
  actual_rate_year_count_non_immigrant = france_non_immigrant_rate_summary$year_count,
  immigration_years_used_immigrant = "2020",
  immigration_years_used_non_immigrant = "2020",
  emigration_years_used_immigrant = "2019, 2020",
  emigration_years_used_non_immigrant = "2019, 2020",
  immigration_profile_source_immigrant = "country_specific_microdata_iran",
  immigration_profile_source_non_immigrant = "country_specific_microdata_iran",
  emigration_profile_source_immigrant = "country_specific_microdata_balance",
  emigration_profile_source_non_immigrant = "country_specific_microdata_balance",
  nativity_population_source = "insee_rp2019_2020_microdata"
)

europe_historical_all <- map_dfr(
  europe_country_results_large,
  function(country_result) {
    country_result$historical %>%
      mutate(
        geo = country_result$metadata$geo,
        country_name = country_result$metadata$country_name
      )
  }
)

europe_common_start_year <- europe_metadata %>%
  summarize(common_start_year = max(earliest_historical_year, na.rm = TRUE)) %>%
  pull(common_start_year)

# prepare france data for the multi-country faceted comparison
france_projection_subset_for_facets <- france_projection_subset %>%
  mutate(
    geo = "FR",
    country_name = "France",
    net_migration_rate = net_migration_rate_immigrant,
    scenario_type = if_else(
      abs(net_migration_rate_immigrant - france_actual_rate) < 1e-12,
      "highlighted",
      "regular"
    )
  ) %>%
  filter(year >= max(europe_common_start_year, projection_start_year_france))

france_historical_for_facets <- france_historical_with_baseline_data %>%
  transmute(
    geo = "FR",
    country_name = "France",
    year,
    support_ratio
  ) %>%
  filter(year >= europe_common_start_year)

france_metadata_for_facets <- tibble(
  geo = "FR",
  country_name = "France",
  earliest_historical_year = min(france_historical_with_baseline_data$year, na.rm = TRUE),
  projection_start_year = projection_start_year_france
)

# filter dense eurostat outputs to the subset used for the faceted chart
europe_chart_rate_lookup <- europe_metadata %>%
  transmute(
    geo,
    avg_actual_net_migration_rate_immigrant,
    chart_rate_set = map(
      avg_actual_net_migration_rate_immigrant,
      ~ build_scenario_grid_with_highlight(
        base_rates = chart_rate_grid,
        highlighted_rate = .x
      )
    )
  )

europe_projection_subset <- europe_projection_large %>%
  left_join(
    europe_chart_rate_lookup %>%
      select(geo, chart_rate_set),
    by = "geo"
  ) %>%
  mutate(
    keep_rate = map2_lgl(
      net_migration_rate,
      chart_rate_set,
      ~ any(abs(.x - .y) < 1e-12)
    )
  ) %>%
  filter(keep_rate, year >= europe_common_start_year) %>%
  select(-chart_rate_set, -keep_rate)

europe_historical_subset <- europe_historical_all %>%
  filter(year >= europe_common_start_year)

europe_projection_subset_comparison <- europe_projection_subset %>%
  bind_rows(france_projection_subset_for_facets)

europe_historical_subset_comparison <- europe_historical_subset %>%
  bind_rows(france_historical_for_facets)

europe_metadata_comparison <- europe_metadata %>%
  bind_rows(france_metadata_for_facets)

europe_faceted_title_fr <- "Ratio de soutien démographique des seniors dans le temps par pays"

europe_faceted_chart_data <- europe_historical_subset_comparison %>%
  mutate(
    series = "historique",
    scenario_type = "historique",
    net_migration_rate = NA_real_
  ) %>%
  bind_rows(
    europe_projection_subset_comparison %>%
      mutate(series = "projection")
  ) %>%
  left_join(
    europe_metadata_comparison %>%
      select(
        geo,
        country_name,
        earliest_historical_year,
        projection_start_year
      ),
    by = c("geo", "country_name")
  ) %>%
  arrange(country_name, net_migration_rate, year)

write_chart_data_csv(
  data = europe_faceted_chart_data,
  chart_title = europe_faceted_title_fr
)

europe_faceted_plot_fr <- plot_faceted_oasr_fr(
  historical_data = europe_historical_subset_comparison,
  projection_data = europe_projection_subset_comparison,
  metadata_data = europe_metadata_comparison,
  common_start_year = europe_common_start_year,
  end_projection_year = end_projection_year
) +
  labs(
    caption = paste0(
      "Source : Eurostat (demo_pjanbroad, demo_pjan, migr_pop4ctb, demo_facbc, demo_magec, migr_imm4ctb, migr_emi4ctb), ONS LTIM table 1 (taux migratoires du Royaume-Uni), et INSEE (RP2019-2020, morta_niv, IP2050, demo-pop-france, fm_dod_struct_pop.4) - Graphique : Philippe Lemoine (@phl43)\n",
      "note : le scénario mis en évidence utilise la moyenne du taux de migration nette des immigrés sur les ",
      europe_env$actual_rate_lookback_years_immigrant,
      " dernières années disponibles\n",
      "le taux de migration nette des non-immigrés est maintenu à sa moyenne des ",
      europe_env$actual_rate_lookback_years_non_immigrant,
      " dernières années disponibles"
    )
  )

ggsave(
  filename = europe_faceted_chart_path,
  plot = europe_faceted_plot_fr,
  width = 22,
  height = 16,
  dpi = 300,
  limitsize = FALSE
)

europe_faceted_plot_en <- europe_env$plot_faceted_oasr(
  historical_data = europe_historical_subset_comparison,
  projection_data = europe_projection_subset_comparison,
  metadata_data = europe_metadata_comparison,
  common_start_year = europe_common_start_year,
  end_projection_year = end_projection_year
) +
  labs(
    caption = paste0(
      "Source: Eurostat (demo_pjanbroad, demo_pjan, migr_pop4ctb, demo_facbc, demo_magec, migr_imm4ctb, migr_emi4ctb), ONS LTIM table 1 (UK migration rates), and INSEE (RP2019-2020, morta_niv, IP2050, demo-pop-france, fm_dod_struct_pop.4) - Chart by Philippe Lemoine (@phl43)\n",
      "note: highlighted scenario uses average immigrant net migration rate over the last ",
      europe_env$actual_rate_lookback_years_immigrant,
      " available years\n",
      "non-immigrant net migration rate is fixed at its average over the last ",
      europe_env$actual_rate_lookback_years_non_immigrant,
      " available years"
    )
  )

ggsave(
  filename = europe_faceted_chart_path_en,
  plot = europe_faceted_plot_en,
  width = 22,
  height = 16,
  dpi = 300,
  limitsize = FALSE
)

# compute eurostat required-rate summaries and export csv + png table
europe_reference_oasr_historical <- europe_env$historical_oasr %>%
  filter(
    year == reference_year,
    geo %in% europe_metadata$geo
  ) %>%
  transmute(
    geo,
    oasr_reference_historical = oasr
  )

europe_reference_oasr_projection <- europe_projection_large %>%
  filter(year == reference_year) %>%
  group_by(geo) %>%
  summarize(
    oasr_reference_projection = first(support_ratio),
    .groups = "drop"
  )

europe_reference_oasr <- europe_metadata %>%
  select(geo) %>%
  distinct() %>%
  left_join(
    europe_reference_oasr_historical,
    by = "geo"
  ) %>%
  left_join(
    europe_reference_oasr_projection,
    by = "geo"
  ) %>%
  mutate(
    oasr_reference = coalesce(
      oasr_reference_historical,
      oasr_reference_projection
    )
  ) %>%
  select(
    geo,
    oasr_reference
  )

europe_required_summary_base <- build_required_summary(
  projection_data = europe_projection_large,
  metadata_data = europe_metadata,
  reference_data = europe_reference_oasr,
  end_year = end_projection_year,
  end_oasr_evaluator_by_geo = europe_end_oasr_evaluator_by_geo,
  search_min_rate = 0,
  search_max_rate = search_max_rate,
  search_oasr_tolerance = search_oasr_tolerance,
  search_rate_tolerance = search_rate_tolerance,
  search_max_expansion_iterations = search_max_expansion_iterations,
  search_max_bisection_iterations = search_max_bisection_iterations
) %>%
  mutate(
    rate_definition = "immigrant_net_migration_rate"
  )

europe_required_summary <- europe_required_summary_base %>%
  filter(geo != "FR") %>%
  bind_rows(
    france_required_summary %>%
      select(names(europe_required_summary_base))
  ) %>%
  arrange(country_name)

europe_required_table_title_fr <- "Multiples du taux de migration effectif nécessaires en 2050 par pays"

write_chart_data_csv(
  data = europe_required_summary,
  chart_title = europe_required_table_title_fr
)

write_csv(
  europe_required_summary,
  europe_required_summary_path
)

europe_required_table_plot_fr <- plot_required_multiple_table_fr(
  summary_data = europe_required_summary,
  plot_title = europe_required_table_title_fr
)

ggsave(
  filename = europe_required_summary_png_path,
  plot = europe_required_table_plot_fr,
  width = 20,
  height = 12,
  dpi = 300,
  limitsize = FALSE
)

europe_required_table_plot_en <- plot_required_multiple_table(
  summary_data = europe_required_summary,
  plot_title = "Multiples of actual migration rate needed in 2050 by country"
)

ggsave(
  filename = europe_required_summary_png_path_en,
  plot = europe_required_table_plot_en,
  width = 20,
  height = 12,
  dpi = 300,
  limitsize = FALSE
)

# ##############################################################################
# ######################## ADDITIONAL REQUESTED CHARTS ##########################
# ##############################################################################

# combine france and eurostat projections to compute the aging-mitigation effect
france_projection_large_comparison <- france_projection_chart %>%
  mutate(
    geo = "FR",
    country_name = "France",
    net_migration_rate = net_migration_rate_immigrant,
    scenario_type = if_else(
      abs(net_migration_rate_immigrant - france_actual_rate) < 1e-12,
      "highlighted",
      "regular"
    )
  )

europe_projection_large_comparison <- europe_projection_large %>%
  filter(geo != "FR") %>%
  bind_rows(france_projection_large_comparison)

oasr_current_2050 <- europe_projection_large_comparison %>%
  filter(
    year == end_projection_year,
    scenario_type == "highlighted"
  ) %>%
  group_by(geo, country_name) %>%
  summarize(
    oasr_current = first(support_ratio),
    .groups = "drop"
  )

oasr_aging_effect_by_country <- europe_required_summary %>%
  left_join(
    oasr_current_2050,
    by = c("geo", "country_name")
  ) %>%
  mutate(
    aging_measure_current = if_else(
      !is.na(oasr_reference) & !is.na(oasr_current),
      oasr_reference - oasr_current,
      NA_real_
    ),
    aging_measure_zero = if_else(
      !is.na(oasr_reference) & !is.na(oasr_zero),
      oasr_reference - oasr_zero,
      NA_real_
    ),
    mitigation_effect = if_else(
      abs(aging_measure_zero) > 1e-12,
      1 - (aging_measure_current / aging_measure_zero),
      NA_real_
    )
  ) %>%
  filter(!is.na(mitigation_effect)) %>%
  arrange(desc(mitigation_effect))

europe_aging_effect_title_fr <- "Effet de l'immigration actuelle sur l'impact du vieillissement en 2050"

write_chart_data_csv(
  data = oasr_aging_effect_by_country,
  chart_title = europe_aging_effect_title_fr
)

europe_aging_effect_plot_fr <- plot_oasr_aging_effect_bar_fr(
  oasr_aging_effect_data = oasr_aging_effect_by_country,
  start_year = reference_year,
  end_year = end_projection_year
)

ggsave(
  filename = europe_aging_effect_chart_path,
  plot = europe_aging_effect_plot_fr,
  width = 16,
  height = 11,
  dpi = 300,
  limitsize = FALSE
)

europe_aging_effect_plot_en <- plot_oasr_aging_effect_bar(
  oasr_aging_effect_data = oasr_aging_effect_by_country,
  start_year = reference_year,
  end_year = end_projection_year
)

ggsave(
  filename = europe_aging_effect_chart_path_en,
  plot = europe_aging_effect_plot_en,
  width = 16,
  height = 11,
  dpi = 300,
  limitsize = FALSE
)

# build the grouped bar chart of required immigrant migration-rate multiples
europe_required_multiples_title_fr <- "Multiples de taux migratoires requis par pays en 2050"

write_chart_data_csv(
  data = europe_required_summary,
  chart_title = europe_required_multiples_title_fr
)

europe_required_multiples_bar_fr <- plot_required_multiples_bar_fr(
  summary_data = europe_required_summary
)

ggsave(
  filename = europe_required_multiples_bar_path,
  plot = europe_required_multiples_bar_fr,
  width = 16,
  height = 11,
  dpi = 300,
  limitsize = FALSE
)

europe_required_multiples_bar_en <- plot_required_multiples_bar(
  summary_data = europe_required_summary
)

ggsave(
  filename = europe_required_multiples_bar_path_en,
  plot = europe_required_multiples_bar_en,
  width = 16,
  height = 11,
  dpi = 300,
  limitsize = FALSE
)

# create a faceted chart of foreign-born arrivals for countries with large mitigation effects
selected_arrivals_countries <- oasr_aging_effect_by_country %>%
  filter(mitigation_effect >= arrivals_effect_threshold) %>%
  arrange(desc(mitigation_effect)) %>%
  pull(country_name) %>%
  as.character() %>%
  unique()

if (length(selected_arrivals_countries) == 0) {
  stop("no countries meet the mitigation-effect threshold for the arrivals chart")
}

selected_arrivals_metadata <- europe_metadata %>%
  filter(country_name %in% selected_arrivals_countries) %>%
  filter(
    !is.na(actual_rate_year_start_immigrant),
    !is.na(actual_rate_year_end_immigrant)
  ) %>%
  mutate(
    country_name = factor(
      country_name,
      levels = selected_arrivals_countries
    )
  )

missing_arrivals_countries <- setdiff(
  selected_arrivals_countries,
  as.character(selected_arrivals_metadata$country_name)
)

if (length(missing_arrivals_countries) > 0) {
  warning(
    paste(
      "missing countries for immigrant-arrivals chart:",
      paste(missing_arrivals_countries, collapse = ", ")
    )
  )
}

selected_foreign_born_arrivals <- europe_env$immigration_totals_nativity %>%
  filter(c_birth == "FOR") %>%
  transmute(
    geo,
    time,
    foreign_born_arrivals = immigration_total
  ) %>%
  inner_join(
    selected_arrivals_metadata %>%
      select(
        geo,
        country_name,
        latest_historical_year,
        actual_rate_year_start_immigrant,
        actual_rate_year_end_immigrant
      ),
    by = "geo"
  ) %>%
  filter(
    time <= latest_historical_year
  ) %>%
  mutate(
    year_group = if_else(
      time >= actual_rate_year_start_immigrant &
        time <= actual_rate_year_end_immigrant,
      "used",
      "other"
    )
  ) %>%
  mutate(
    country_name = factor(
      as.character(country_name),
      levels = selected_arrivals_countries
    )
  ) %>%
  arrange(country_name, time)

if (nrow(selected_foreign_born_arrivals) == 0) {
  stop("no data available to build the selected foreign-born arrivals chart")
}

selected_arrivals_title_fr <- paste0(
  "Arrivées de personnes nées à l'étranger sur la période pour les pays avec ",
  percent(arrivals_effect_threshold, accuracy = 1),
  "+ d'effet atténuateur sur le vieillissement"
)

write_chart_data_csv(
  data = selected_foreign_born_arrivals,
  chart_title = selected_arrivals_title_fr
)

europe_immigrant_arrivals_years_used_plot_fr <- ggplot(
  selected_foreign_born_arrivals,
  aes(
    x = time,
    y = foreign_born_arrivals,
    color = year_group,
    group = country_name
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.5) +
  scale_color_manual(
    values = c(
      other = "grey60",
      used = "steelblue"
    ),
    breaks = c("used", "other"),
    labels = c(
      used = "années retenues pour la moyenne",
      other = "autres années"
    ),
    name = "groupe d'années"
  ) +
  facet_wrap(
    facets = vars(country_name),
    scales = "free_y",
    ncol = 3
  ) +
  theme_bw() +
  ggtitle(
    selected_arrivals_title_fr
  ) +
  xlab("Année") +
  ylab("Nombre d'arrivées de personnes nées à l'étranger") +
  scale_x_continuous(
    breaks = scales::pretty_breaks(n = 8)
  ) +
  scale_y_continuous(
    labels = scales::label_comma(big.mark = " ", decimal.mark = ",")
  ) +
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 90, vjust = 0.5, size = 7),
    axis.text.y = element_text(size = 7),
    strip.text = element_text(size = 9),
    legend.title = element_text(hjust = 0.5),
    legend.position = "bottom"
  ) +
  labs(
    caption = paste0(
      "Source : Eurostat (migr_imm4ctb) - Graphique : Philippe Lemoine (@phl43)\n",
      "note : le graphique inclut uniquement les pays avec un effet atténuateur >= ",
      percent(arrivals_effect_threshold, accuracy = 1),
      " dans la comparaison de l'effet du vieillissement 2020-2050 ; les années en bleu sont celles utilisées pour la moyenne du taux migratoire immigré"
    )
  )

ggsave(
  filename = europe_immigrant_arrivals_years_used_chart_path,
  plot = europe_immigrant_arrivals_years_used_plot_fr,
  width = 20,
  height = 14,
  dpi = 300,
  limitsize = FALSE
)

europe_immigrant_arrivals_years_used_plot_en <- ggplot(
  selected_foreign_born_arrivals,
  aes(
    x = time,
    y = foreign_born_arrivals,
    color = year_group,
    group = country_name
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.5) +
  scale_color_manual(
    values = c(
      other = "grey60",
      used = "steelblue"
    ),
    breaks = c("used", "other"),
    labels = c(
      used = "years used for average rate",
      other = "other years"
    ),
    name = "year group"
  ) +
  facet_wrap(
    facets = vars(country_name),
    scales = "free_y",
    ncol = 3
  ) +
  theme_bw() +
  ggtitle(
    paste0(
      "Foreign-born arrivals over time for countries with ",
      percent(arrivals_effect_threshold, accuracy = 1),
      "+ aging mitigation effect"
    )
  ) +
  xlab("Year") +
  ylab("Number of foreign-born arrivals") +
  scale_x_continuous(
    breaks = scales::pretty_breaks(n = 8)
  ) +
  scale_y_continuous(
    labels = scales::comma
  ) +
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 90, vjust = 0.5, size = 7),
    axis.text.y = element_text(size = 7),
    strip.text = element_text(size = 9),
    legend.title = element_text(hjust = 0.5),
    legend.position = "bottom"
  ) +
  labs(
    caption = paste0(
      "Source: Eurostat (migr_imm4ctb) - Chart by Philippe Lemoine (@phl43)\n",
      "note: chart includes only countries with mitigation effect >= ",
      percent(arrivals_effect_threshold, accuracy = 1),
      " in the 2020-2050 aging-effect comparison; blue years are used for immigrant-rate averaging"
    )
  )

ggsave(
  filename = europe_immigrant_arrivals_years_used_chart_path_en,
  plot = europe_immigrant_arrivals_years_used_plot_en,
  width = 20,
  height = 14,
  dpi = 300,
  limitsize = FALSE
)

# create a latex pdf documenting parameter and initial-condition estimation
build_model_parameter_documentation_pdf(
  europe_metadata = europe_metadata,
  france_metadata = france_method_metadata,
  output_tex_path = model_parameter_documentation_tex_path,
  output_pdf_path = model_parameter_documentation_pdf_path
)

# keep only requested chart images in the results folder
clean_results_directory(
  results_dir = orchestrator_results_dir,
  files_to_keep = unique(c(required_chart_paths, required_csv_paths, csv_results_dir))
)

missing_required_charts <- required_chart_paths[!file.exists(required_chart_paths)]
missing_required_csvs <- required_csv_paths[!file.exists(required_csv_paths)]

if (length(missing_required_charts) > 0) {
  stop(
    paste(
      "missing required output chart files:",
      paste(missing_required_charts, collapse = ", ")
    )
  )
}

if (length(missing_required_csvs) > 0) {
  stop(
    paste(
      "missing required output csv files:",
      paste(missing_required_csvs, collapse = ", ")
    )
  )
}
