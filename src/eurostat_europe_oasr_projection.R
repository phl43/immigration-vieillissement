# load packages
library(countrycode)
library(dplyr)
library(eurostat)
library(furrr)
library(ggplot2)
library(purrr)
library(readr)
library(readxl)
library(scales)
library(stringr)
library(tidyr)

# set reproducibility and parallel settings
set.seed(123)
detected_cores <- suppressWarnings(parallel::detectCores())

if (is.na(detected_cores) || detected_cores < 1) {
  detected_cores <- 1
}

options(mc.cores = detected_cores)

# ##############################################################################
# ############################### PARAMETERS ###################################
# ##############################################################################

# define model and simulation parameters
max_age <- 100
end_projection_year <- 2050
oadr_effect_year <- 2050
oasr_reference_year <- 2020
historical_cutoff_year <- 2020
projection_start_year_default <- historical_cutoff_year + 1
uk_historical_last_year <- 2019
uk_projection_start_year <- uk_historical_last_year + 1
sex_ratio_at_birth <- 105 / 100
immigrant_net_migration_rates <- seq(0, 0.015, by = 0.001)
net_migration_rates <- immigrant_net_migration_rates

# define data-quality and smoothing parameters
lookback_years <- 15
recent_year_floor <- 2000
minimum_age_cells <- 90
minimum_fertility_ages <- 30
max_years_for_mortality <- 1
max_years_for_migration_profiles <- 10
actual_rate_lookback_years_immigrant <- 15
actual_rate_lookback_years_non_immigrant <- 15

# define target countries
eu_uk_geos <- c(
  "AT", "BE", "BG", "HR", "CY", "CZ", "DK", "EE", "FI", "FR", "DE",
  "EL", "HU", "IE", "IT", "LV", "LT", "LU", "MT", "NL", "PL", "PT",
  "RO", "SK", "SI", "ES", "SE", "UK"
)

# define paths for outputs
results_dir <- "results/eurostat_oasr"
charts_dir <- paste0(results_dir, "/country_charts")
uk_ltim_ons_url <- paste0(
  "https://www.ons.gov.uk/file?uri=",
  "/peoplepopulationandcommunity/populationandmigration/internationalmigration/datasets/",
  "longterminternationalimmigrationemigrationandnetmigrationflowsprovisional/",
  "yearendingjune2025/ltimnov25.xlsx"
)
uk_ltim_ons_file <- paste0(tempdir(), "/uk_ltim_yearendingjune2025.xlsx")
destatis_population_totals_url <- paste0(
  "https://www-genesis.destatis.de/genesis-old/downloads/00/tables/",
  "12411-0040_00.csv"
)
destatis_population_totals_file <- paste0(tempdir(), "/destatis_12411_0040.csv")

# source: https://ec.europa.eu/eurostat/databrowser/view/demo_pjanbroad/default/table?lang=en
# source: https://ec.europa.eu/eurostat/databrowser/view/demo_pjan/default/table?lang=en
# source: https://ec.europa.eu/eurostat/databrowser/view/demo_facbc/default/table?lang=en
# source: https://ec.europa.eu/eurostat/databrowser/view/migr_pop4ctb/default/table?lang=en
# source: https://ec.europa.eu/eurostat/databrowser/view/demo_magec/default/table?lang=en
# source: https://ec.europa.eu/eurostat/databrowser/view/migr_imm4ctb/default/table?lang=en
# source: https://ec.europa.eu/eurostat/databrowser/view/migr_emi4ctb/default/table?lang=en
# source: https://ec.europa.eu/eurostat/cache/metadata/en/demo_pop_esms.htm
# source: https://ec.europa.eu/eurostat/cache/metadata/en/migr_immi_esms.htm
# source: https://www-genesis.destatis.de/genesis-old/downloads/00/tables/12411-0040_00.csv

# create output folders
dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(charts_dir, recursive = TRUE, showWarnings = FALSE)

# ##############################################################################
# ################################ FUNCTIONS ##################################
# ##############################################################################

# harmonize the eurostat time column name
harmonize_time_column <- function(data) {
  if ("TIME_PERIOD" %in% names(data)) {
    data %>%
      rename(time = TIME_PERIOD)
  } else {
    data
  }
}

# parse eurostat age codes to single-year ages
parse_age_code <- function(age_code, max_age = 100) {
  case_when(
    age_code == "Y_LT1" ~ 0,
    str_detect(age_code, "^Y[0-9]+$") ~ suppressWarnings(as.numeric(str_remove(age_code, "^Y"))),
    age_code %in% c("Y_OPEN", "Y_GE100") ~ max_age,
    TRUE ~ NA_real_
  )
}

# parse ons year-ending period labels (example: "YE Jun 25 P")
parse_ons_ye_year <- function(period_label) {
  year_short <- str_extract(
    period_label,
    "YE\\s\\w+\\s\\d{2}"
  ) %>%
    str_extract("\\d{2}")

  if_else(
    is.na(year_short),
    NA_real_,
    2000 + as.numeric(year_short)
  )
}

# assert that each expected dataset key is unique
assert_unique_by_keys <- function(data, key_cols, dataset_label) {
  duplicate_rows <- data %>%
    count(across(all_of(key_cols)), name = "n_rows") %>%
    filter(n_rows > 1)

  if (nrow(duplicate_rows) > 0) {
    stop(
      paste0(
        "duplicate rows detected in ",
        dataset_label,
        " for keys: ",
        paste(key_cols, collapse = ", ")
      )
    )
  }
}

# assert that age parsing does not collapse multiple raw age codes into one cell
assert_no_age_num_overlap <- function(data, key_cols, dataset_label) {
  overlapping_rows <- data %>%
    count(across(all_of(key_cols)), name = "n_age_codes") %>%
    filter(n_age_codes > 1)

  if (nrow(overlapping_rows) > 0) {
    stop(
      paste0(
        "age-code overlap detected in ",
        dataset_label,
        " after parsing ages for keys: ",
        paste(key_cols, collapse = ", ")
      )
    )
  }
}

# resolve overlaps created by open-ended age codes
resolve_age_num_overlap <- function(data, key_cols, dataset_label) {
  overlap_summary <- data %>%
    group_by(across(all_of(key_cols))) %>%
    summarize(
      n_age_codes = n_distinct(age),
      n_non_open_age_codes = n_distinct(age[!age %in% c("Y_OPEN", "Y_GE100")]),
      .groups = "drop"
    )

  unexpected_overlaps <- overlap_summary %>%
    filter(
      n_age_codes > 1,
      n_non_open_age_codes > 1
    )

  if (nrow(unexpected_overlaps) > 0) {
    stop(
      paste0(
        "unexpected age-code overlap detected in ",
        dataset_label,
        " outside open-ended age definitions"
      )
    )
  }

  open_age_overlaps <- overlap_summary %>%
    filter(n_age_codes > 1) %>%
    nrow()

  if (open_age_overlaps > 0) {
    message(
      paste0(
        "resolved ",
        open_age_overlaps,
        " open-age overlaps in ",
        dataset_label,
        " by preferring Y_GE100 over Y_OPEN"
      )
    )
  }

  data %>%
    mutate(
      age_code_priority = case_when(
        age == "Y_GE100" ~ 1L,
        age == "Y_OPEN" ~ 2L,
        TRUE ~ 3L
      )
    ) %>%
    group_by(across(all_of(key_cols))) %>%
    arrange(age_code_priority, age, .by_group = TRUE) %>%
    slice_head(n = 1) %>%
    ungroup() %>%
    select(-age_code_priority)
}

# resolve dual age-definition cells by preferring one definition everywhere
resolve_agedef_series <- function(data, value_col, preferred_agedef = "COMPLET") {
  fallback_agedef <- if (preferred_agedef == "COMPLET") "REACH" else "COMPLET"

  dual_definition_cells <- data %>%
    group_by(geo, time, sex, c_birth, age_num) %>%
    summarize(
      n_agedef = n_distinct(agedef),
      .groups = "drop"
    ) %>%
    filter(n_agedef > 1) %>%
    nrow()

  if (dual_definition_cells > 0) {
    message(
      paste0(
        "resolved ",
        dual_definition_cells,
        " cells with both age definitions using ",
        preferred_agedef,
        " preference"
      )
    )
  }

  data %>%
    group_by(geo, time, sex, c_birth, age_num) %>%
    summarize(
      value = case_when(
        any(agedef == preferred_agedef) ~ sum(.data[[value_col]][agedef == preferred_agedef], na.rm = TRUE),
        any(agedef == fallback_agedef) ~ sum(.data[[value_col]][agedef == fallback_agedef], na.rm = TRUE),
        TRUE ~ sum(.data[[value_col]], na.rm = TRUE)
      ),
      .groups = "drop"
    )
}

# age the population by one year using age-specific mortality
age_one_year <- function(population_vector, mortality_vector) {
  highest_age <- length(population_vector) - 1
  population_next <- numeric(length(population_vector))

  population_next[2:(highest_age + 1)] <- population_vector[1:highest_age] * (1 - mortality_vector[1:highest_age])
  population_next[highest_age + 1] <- population_next[highest_age + 1] + population_vector[highest_age + 1] * (1 - mortality_vector[highest_age + 1])

  population_next
}

# compute the old-age support ratio from male and female population vectors
compute_oasr <- function(population_male, population_female) {
  ages <- 0:(length(population_male) - 1)
  total_population <- population_male + population_female
  denominator <- sum(total_population[ages >= 65], na.rm = TRUE)

  if (denominator <= 0) {
    return(NA_real_)
  }

  sum(total_population[ages >= 15 & ages <= 64], na.rm = TRUE) / denominator
}

# extract recent years with enough data for age-sex components
get_recent_component_years <- function(
  availability_data,
  geo_code,
  latest_hist_year,
  lookback_years,
  max_years
) {
  availability_data %>%
    filter(
      geo == geo_code,
      time <= latest_hist_year,
      time >= latest_hist_year - lookback_years,
      n_sex == 2,
      n_age >= minimum_age_cells
    ) %>%
    arrange(time) %>%
    pull(time) %>%
    tail(max_years)
}

# safely return the latest year from a numeric vector
safe_latest_year <- function(year_vector) {
  if (length(year_vector) == 0 || all(is.na(year_vector))) {
    return(NA_real_)
  }

  max(year_vector, na.rm = TRUE)
}

# build nativity-specific male and female base population vectors
build_population_vectors <- function(
  population_data,
  nativity_population_data,
  geo_code,
  base_year,
  nativity_population_year,
  max_age
) {
  total_population <- population_data %>%
    filter(
      geo == geo_code,
      time == base_year,
      sex %in% c("M", "F")
    ) %>%
    complete(
      sex = c("M", "F"),
      age_num = 0:max_age,
      fill = list(population = 0)
    ) %>%
    arrange(sex, age_num)

  nativity_shares <- nativity_population_data %>%
    filter(
      geo == geo_code,
      time == nativity_population_year,
      sex %in% c("M", "F"),
      c_birth %in% c("NAT", "FOR")
    ) %>%
    group_by(sex, c_birth, age_num) %>%
    summarize(population = sum(population, na.rm = TRUE), .groups = "drop") %>%
    complete(
      sex = c("M", "F"),
      c_birth = c("NAT", "FOR"),
      age_num = 0:max_age,
      fill = list(population = 0)
    ) %>%
    pivot_wider(
      names_from = c_birth,
      values_from = population,
      values_fill = 0
    ) %>%
    group_by(sex) %>%
    mutate(
      share_native_age = if_else(
        NAT + FOR > 0,
        NAT / (NAT + FOR),
        NA_real_
      ),
      share_native_sex = if_else(
        sum(NAT + FOR, na.rm = TRUE) > 0,
        sum(NAT, na.rm = TRUE) / sum(NAT + FOR, na.rm = TRUE),
        NA_real_
      )
    ) %>%
    ungroup() %>%
    mutate(
      share_native = coalesce(share_native_age, share_native_sex, 0.5)
    ) %>%
    select(sex, age_num, share_native)

  split_population <- total_population %>%
    left_join(nativity_shares, by = c("sex", "age_num")) %>%
    mutate(
      share_native = replace_na(share_native, 0.5),
      population_native = population * share_native,
      population_foreign = pmax(population - population_native, 0)
    )

  native_male <- split_population %>%
    filter(sex == "M") %>%
    arrange(age_num) %>%
    pull(population_native)

  native_female <- split_population %>%
    filter(sex == "F") %>%
    arrange(age_num) %>%
    pull(population_native)

  foreign_male <- split_population %>%
    filter(sex == "M") %>%
    arrange(age_num) %>%
    pull(population_foreign)

  foreign_female <- split_population %>%
    filter(sex == "F") %>%
    arrange(age_num) %>%
    pull(population_foreign)

  list(
    native_male = native_male,
    native_female = native_female,
    foreign_male = foreign_male,
    foreign_female = foreign_female
  )
}

# build nativity-specific fertility vectors by single-year age
build_fertility_vectors <- function(
  fertility_data,
  geo_code,
  fertility_year,
  max_age
) {
  fertility_native <- fertility_data %>%
    filter(
      geo == geo_code,
      time == fertility_year,
      c_birth == "NAT"
    ) %>%
    complete(age_num = 15:49, fill = list(asfr = 0)) %>%
    arrange(age_num)

  fertility_foreign <- fertility_data %>%
    filter(
      geo == geo_code,
      time == fertility_year,
      c_birth == "FOR"
    ) %>%
    complete(age_num = 15:49, fill = list(asfr = 0)) %>%
    arrange(age_num)

  fertility_vector_native <- rep(0, max_age + 1)
  fertility_vector_foreign <- rep(0, max_age + 1)
  fertility_vector_native[fertility_native$age_num + 1] <- fertility_native$asfr
  fertility_vector_foreign[fertility_foreign$age_num + 1] <- fertility_foreign$asfr

  list(
    native = fertility_vector_native,
    foreign = fertility_vector_foreign
  )
}

# build mortality vectors by sex from deaths and population exposures
build_mortality_vectors <- function(
  mortality_data,
  population_data,
  geo_code,
  mortality_years,
  max_age
) {
  mortality_rates <- mortality_data %>%
    filter(
      geo == geo_code,
      time %in% mortality_years,
      sex %in% c("M", "F")
    ) %>%
    inner_join(
      population_data %>%
        filter(
          geo == geo_code,
          time %in% mortality_years,
          sex %in% c("M", "F")
        ),
      by = c("geo", "time", "sex", "age_num")
    ) %>%
    mutate(
      mortality_rate = if_else(population > 0, deaths / population, NA_real_)
    ) %>%
    group_by(sex, age_num) %>%
    summarize(
      mortality_rate = mean(mortality_rate, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    group_by(sex) %>%
    complete(age_num = 0:max_age) %>%
    arrange(age_num) %>%
    fill(mortality_rate, .direction = "downup") %>%
    ungroup() %>%
    mutate(
      mortality_rate = replace_na(mortality_rate, 0),
      mortality_rate = pmin(pmax(mortality_rate, 0), 0.999)
    )

  mortality_male <- mortality_rates %>%
    filter(sex == "M") %>%
    arrange(age_num) %>%
    pull(mortality_rate)

  mortality_female <- mortality_rates %>%
    filter(sex == "F") %>%
    arrange(age_num) %>%
    pull(mortality_rate)

  list(
    male = mortality_male,
    female = mortality_female
  )
}

# convert flow counts by age and sex into a normalized profile
build_flow_profile <- function(
  flow_data_subset,
  flow_col,
  max_age
) {
  profile_data <- flow_data_subset %>%
    group_by(sex, age_num) %>%
    summarize(flow = sum(.data[[flow_col]], na.rm = TRUE), .groups = "drop")

  total_flow <- sum(profile_data$flow, na.rm = TRUE)

  if (is.na(total_flow) || total_flow <= 0) {
    return(NULL)
  }

  profile_data <- profile_data %>%
    mutate(share = flow / total_flow)

  profile_male <- profile_data %>%
    filter(sex == "M") %>%
    complete(age_num = 0:max_age, fill = list(share = 0)) %>%
    arrange(age_num) %>%
    pull(share)

  profile_female <- profile_data %>%
    filter(sex == "F") %>%
    complete(age_num = 0:max_age, fill = list(share = 0)) %>%
    arrange(age_num) %>%
    pull(share)

  list(
    male = profile_male,
    female = profile_female
  )
}

# build a uniform age-sex flow profile as a last-resort fallback
build_uniform_flow_profile <- function(max_age) {
  list(
    male = rep(0.5 / (max_age + 1), max_age + 1),
    female = rep(0.5 / (max_age + 1), max_age + 1)
  )
}

# run one migration scenario and return the annual support-ratio path
project_oasr_time_series <- function(
  population_native_male_start,
  population_native_female_start,
  population_foreign_male_start,
  population_foreign_female_start,
  fertility_native,
  fertility_foreign,
  mortality_male,
  mortality_female,
  immigration_profile_immigrant_male,
  immigration_profile_immigrant_female,
  emigration_profile_immigrant_male,
  emigration_profile_immigrant_female,
  immigration_profile_non_immigrant_male,
  immigration_profile_non_immigrant_female,
  emigration_profile_non_immigrant_male,
  emigration_profile_non_immigrant_female,
  net_migration_rate_immigrant,
  net_migration_rate_non_immigrant,
  start_year,
  end_year,
  sex_ratio_at_birth
) {
  male_share_birth <- sex_ratio_at_birth / (1 + sex_ratio_at_birth)
  years <- start_year:end_year
  support_ratio <- numeric(length(years))

  population_native_male <- population_native_male_start
  population_native_female <- population_native_female_start
  population_foreign_male <- population_foreign_male_start
  population_foreign_female <- population_foreign_female_start

  total_population_male <- population_native_male + population_foreign_male
  total_population_female <- population_native_female + population_foreign_female
  support_ratio[1] <- compute_oasr(total_population_male, total_population_female)

  for (index in seq_len(length(years) - 1)) {
    total_population <- sum(
      total_population_male,
      na.rm = TRUE
    ) + sum(
      total_population_female,
      na.rm = TRUE
    )
    births_native <- sum(population_native_female * fertility_native, na.rm = TRUE)
    births_foreign <- sum(population_foreign_female * fertility_foreign, na.rm = TRUE)
    births_total <- births_native + births_foreign

    population_native_male <- age_one_year(population_native_male, mortality_male)
    population_native_female <- age_one_year(population_native_female, mortality_female)
    population_foreign_male <- age_one_year(population_foreign_male, mortality_male)
    population_foreign_female <- age_one_year(population_foreign_female, mortality_female)

    population_native_male[1] <- population_native_male[1] + births_total * male_share_birth
    population_native_female[1] <- population_native_female[1] + births_total * (1 - male_share_birth)

    net_migrants_immigrant <- net_migration_rate_immigrant * total_population
    net_migrants_non_immigrant <- net_migration_rate_non_immigrant * total_population

    if (net_migrants_immigrant >= 0) {
      population_foreign_male <- pmax(
        population_foreign_male + net_migrants_immigrant * immigration_profile_immigrant_male,
        0
      )
      population_foreign_female <- pmax(
        population_foreign_female + net_migrants_immigrant * immigration_profile_immigrant_female,
        0
      )
    } else {
      population_foreign_male <- pmax(
        population_foreign_male + net_migrants_immigrant * emigration_profile_immigrant_male,
        0
      )
      population_foreign_female <- pmax(
        population_foreign_female + net_migrants_immigrant * emigration_profile_immigrant_female,
        0
      )
    }

    if (net_migrants_non_immigrant >= 0) {
      population_native_male <- pmax(
        population_native_male + net_migrants_non_immigrant * immigration_profile_non_immigrant_male,
        0
      )
      population_native_female <- pmax(
        population_native_female + net_migrants_non_immigrant * immigration_profile_non_immigrant_female,
        0
      )
    } else {
      population_native_male <- pmax(
        population_native_male + net_migrants_non_immigrant * emigration_profile_non_immigrant_male,
        0
      )
      population_native_female <- pmax(
        population_native_female + net_migrants_non_immigrant * emigration_profile_non_immigrant_female,
        0
      )
    }

    total_population_male <- population_native_male + population_foreign_male
    total_population_female <- population_native_female + population_foreign_female

    support_ratio[index + 1] <- compute_oasr(total_population_male, total_population_female)
  }

  tibble(
    year = years,
    support_ratio = support_ratio,
    net_migration_rate_immigrant = net_migration_rate_immigrant,
    net_migration_rate_non_immigrant = net_migration_rate_non_immigrant,
    net_migration_rate_global = net_migration_rate_immigrant + net_migration_rate_non_immigrant,
    net_migration_rate = net_migration_rate_immigrant
  )
}

# create one chart per country with historical and projected trajectories
plot_country_oasr <- function(
  historical_data,
  projection_data,
  country_name,
  projection_start_year,
  end_projection_year,
  highlighted_rate = NA_real_
) {
  if (is.na(highlighted_rate)) {
    plot_data <- projection_data %>%
      mutate(scenario_type = "regular")
  } else {
    plot_data <- projection_data %>%
      mutate(
        scenario_type = if_else(
          abs(net_migration_rate_immigrant - highlighted_rate) < 1e-12,
          "highlighted",
          "regular"
        )
      )
  }

  label_data <- plot_data %>%
    filter(year == end_projection_year) %>%
    mutate(label = percent(net_migration_rate_immigrant, accuracy = 0.01))

  earliest_year <- min(c(historical_data$year, projection_data$year), na.rm = TRUE)

  ggplot() +
    geom_line(
      data = plot_data,
      aes(
        x = year,
        y = support_ratio,
        group = net_migration_rate_immigrant,
        color = scenario_type
      ),
      linewidth = 1,
      alpha = 0.75
    ) +
    geom_text(
      data = label_data,
      aes(
        x = year,
        y = support_ratio,
        label = label,
        color = scenario_type
      ),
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
    geom_line(
      data = historical_data,
      aes(x = year, y = support_ratio),
      linewidth = 1,
      color = "black"
    ) +
    geom_vline(
      xintercept = projection_start_year - 1,
      linetype = "dashed",
      color = "grey40"
    ) +
    theme_bw() +
    ggtitle(
      paste0("Old-age support ratio over time (", country_name, ")")
    ) +
    xlab("Year") +
    ylab("Old-age support ratio (ages 15-64 / 65+)") +
    scale_x_continuous(
      limits = c(earliest_year, end_projection_year + 2),
      breaks = seq(earliest_year, end_projection_year, by = 5)
    ) +
    theme(
      plot.title = element_text(hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      axis.text.x = element_text(angle = 90, vjust = 0.5),
      legend.title = element_text(hjust = 0.5)
    ) +
    labs(
      caption = "Source: Eurostat (demo_pjanbroad, demo_pjan, migr_pop4ctb, demo_facbc, demo_magec, migr_imm4ctb, migr_emi4ctb) and ONS LTIM table 1 (UK migration rates) - Chart by Philippe Lemoine (@phl43)"
    )
}

# create a faceted chart with historical and projected oasr trajectories
plot_faceted_oasr <- function(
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
    select(
      country_name,
      projection_start_year
    ) %>%
    distinct()

  ggplot() +
    geom_line(
      data = projection_regular,
      aes(
        x = year,
        y = support_ratio,
        group = net_migration_rate_immigrant,
        color = "regular scenarios"
      ),
      linewidth = 0.55,
      alpha = 0.35
    ) +
    geom_line(
      data = projection_highlighted,
      aes(
        x = year,
        y = support_ratio,
        group = net_migration_rate_immigrant,
        color = "15-year immigrant-rate scenario"
      ),
      linewidth = 0.9,
      alpha = 0.9
    ) +
    geom_line(
      data = historical_data,
      aes(
        x = year,
        y = support_ratio,
        color = "historical"
      ),
      linewidth = 0.8
    ) +
    geom_vline(
      data = vline_data,
      aes(xintercept = projection_start_year - 1),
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
        "historical" = "black",
        "regular scenarios" = "steelblue",
        "15-year immigrant-rate scenario" = "#E69F00"
      ),
      name = "series"
    ) +
    theme_bw() +
    ggtitle("Old-age support ratio over time by country") +
    xlab("Year") +
    ylab("Old-age support ratio (ages 15-64 / 65+)") +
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
        "Source: Eurostat (demo_pjanbroad, demo_pjan, migr_pop4ctb, demo_facbc, demo_magec, migr_imm4ctb, migr_emi4ctb) and ONS LTIM table 1 (UK migration rates) - Chart by Philippe Lemoine (@phl43)\n",
        "note: all facets start in ",
        common_start_year,
        " and highlighted scenarios use the average immigrant net migration rate over the last ",
        actual_rate_lookback_years_immigrant,
        " available years"
      )
    )
}

# create a bar chart of old-age dependency ratio differences by country
plot_oadr_difference_bar <- function(
  oadr_difference_data,
  projection_year
) {
  plot_data <- oadr_difference_data %>%
    arrange(desc(oadr_difference_pct)) %>%
    mutate(
      country_name = factor(country_name, levels = country_name),
      effect_direction = if_else(
        oadr_difference_pct >= 0,
        "higher with average immigrant migration",
        "lower with average immigrant migration"
      ),
      label = paste0(sprintf("%.1f", oadr_difference_pct), "%")
    )

  ggplot(
    plot_data,
    aes(
      x = country_name,
      y = oadr_difference_pct,
      fill = effect_direction
    )
  ) +
    geom_col(width = 0.75) +
    geom_text(
      aes(
        y = oadr_difference_pct / 2,
        label = label
      ),
      color = "white",
      size = 2.3
    ) +
    geom_hline(
      yintercept = 0,
      linetype = "dashed",
      color = "grey40"
    ) +
    scale_fill_manual(
      values = c(
        "higher with average immigrant migration" = "#E69F00",
        "lower with average immigrant migration" = "steelblue"
      ),
      name = "effect"
    ) +
    theme_bw() +
    ggtitle(
      paste0(
        "Difference in old-age dependency ratio at ",
        projection_year,
        " by country"
      )
    ) +
    xlab("Country") +
    ylab("Difference in old-age dependency ratio (%)") +
    theme(
      plot.title = element_text(hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      axis.text.x = element_text(angle = 90, vjust = 0.5),
      legend.title = element_text(hjust = 0.5)
    ) +
    labs(
      caption = paste0(
        "Source: Eurostat (demo_pjanbroad, demo_pjan, migr_pop4ctb, demo_facbc, demo_magec, migr_imm4ctb, migr_emi4ctb) and ONS LTIM table 1 (UK migration rates) - Chart by Philippe Lemoine (@phl43)\n",
        "note: difference = 100 * (oadr at average immigrant net migration rate over last ",
        actual_rate_lookback_years_immigrant,
        " available years - oadr at zero immigrant net migration) / oadr at zero immigrant net migration"
      )
    )
}

# create a bar chart of relative oasr aging effects by country
plot_oasr_aging_effect_bar <- function(
  oasr_aging_effect_data,
  start_year,
  end_year
) {
  plot_data <- oasr_aging_effect_data %>%
    arrange(desc(aging_effect_pct)) %>%
    mutate(
      country_name = factor(country_name, levels = country_name),
      effect_direction = if_else(
        aging_effect_pct <= 0,
        "less aging with average immigrant migration",
        "more aging with average immigrant migration"
      ),
      label = paste0(sprintf("%.1f", aging_effect_pct), "%")
    )

  ggplot(
    plot_data,
    aes(
      x = country_name,
      y = aging_effect_pct,
      fill = effect_direction
    )
  ) +
    geom_col(width = 0.75) +
    geom_text(
      aes(
        y = aging_effect_pct / 2,
        label = label
      ),
      color = "white",
      size = 2.3
    ) +
    geom_hline(
      yintercept = 0,
      linetype = "dashed",
      color = "grey40"
    ) +
    scale_fill_manual(
      values = c(
        "less aging with average immigrant migration" = "#E69F00",
        "more aging with average immigrant migration" = "steelblue"
      ),
      name = "effect"
    ) +
    theme_bw() +
    ggtitle(
      paste0(
        "Effect of average immigrant net migration on OASR aging from ",
        start_year,
        " to ",
        end_year,
        " by country"
      )
    ) +
    xlab("Country") +
    ylab("Difference in OASR aging factor (%)") +
    theme(
      plot.title = element_text(hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      axis.text.x = element_text(angle = 90, vjust = 0.5),
      legend.title = element_text(hjust = 0.5)
    ) +
    labs(
      caption = paste0(
        "Source: Eurostat (demo_pjanbroad, demo_pjan, migr_pop4ctb, demo_facbc, demo_magec, migr_imm4ctb, migr_emi4ctb) and ONS LTIM table 1 (UK migration rates) - Chart by Philippe Lemoine (@phl43)\n",
        "note: aging factor = oasr in ",
        start_year,
        " / oasr in ",
        end_year,
        "\n",
        "difference = 100 * (aging factor at average immigrant net migration rate over last ",
        actual_rate_lookback_years_immigrant,
        " available years - aging factor at zero immigrant net migration) / aging factor at zero immigrant net migration"
      )
    )
}

# run all scenarios for one country and return projection outputs
run_country_projection <- function(
  country_row,
  historical_oasr,
  population_data,
  nativity_population_data,
  fertility_data,
  mortality_data,
  immigration_data,
  emigration_data,
  pooled_migration_profiles,
  net_migration_rates,
  max_age,
  end_projection_year,
  sex_ratio_at_birth
) {
  geo_code <- country_row$geo
  country_name <- country_row$country_name
  base_year <- country_row$baseline_year
  projection_start_year <- country_row$projection_start_year
  nativity_population_year <- country_row$nativity_population_year
  fertility_year <- country_row$fertility_year
  immigration_profile_source_immigrant <- country_row$immigration_profile_source_immigrant
  immigration_profile_source_non_immigrant <- country_row$immigration_profile_source_non_immigrant
  emigration_profile_source_immigrant <- country_row$emigration_profile_source_immigrant
  emigration_profile_source_non_immigrant <- country_row$emigration_profile_source_non_immigrant
  mortality_years <- unlist(country_row$mortality_years)
  immigration_years_immigrant <- unlist(country_row$immigration_years_immigrant)
  immigration_years_non_immigrant <- unlist(country_row$immigration_years_non_immigrant)
  emigration_years_immigrant <- unlist(country_row$emigration_years_immigrant)
  emigration_years_non_immigrant <- unlist(country_row$emigration_years_non_immigrant)
  avg_actual_net_migration_rate_immigrant <- country_row$avg_actual_net_migration_rate_immigrant
  avg_actual_net_migration_rate_non_immigrant <- country_row$avg_actual_net_migration_rate_non_immigrant
  avg_actual_net_migration_rate <- avg_actual_net_migration_rate_immigrant
  country_net_migration_rates <- net_migration_rates

  if (!is.na(avg_actual_net_migration_rate_immigrant)) {
    closest_rate_index <- which.min(abs(country_net_migration_rates - avg_actual_net_migration_rate_immigrant))
    country_net_migration_rates[closest_rate_index] <- avg_actual_net_migration_rate_immigrant
    country_net_migration_rates <- sort(country_net_migration_rates)
  }

  # keep a zero-immigrant-migration counterfactual for comparison charts
  country_net_migration_rates <- sort(unique(c(country_net_migration_rates, 0)))

  population_vectors <- build_population_vectors(
    population_data = population_data,
    nativity_population_data = nativity_population_data,
    geo_code = geo_code,
    base_year = base_year,
    nativity_population_year = nativity_population_year,
    max_age = max_age
  )

  fertility_vectors <- build_fertility_vectors(
    fertility_data = fertility_data,
    geo_code = geo_code,
    fertility_year = fertility_year,
    max_age = max_age
  )

  mortality_vectors <- build_mortality_vectors(
    mortality_data = mortality_data,
    population_data = population_data,
    geo_code = geo_code,
    mortality_years = mortality_years,
    max_age = max_age
  )

  if (immigration_profile_source_immigrant == "country_specific") {
    immigration_profile_immigrant <- build_flow_profile(
      flow_data_subset = immigration_data %>%
        filter(
          geo == geo_code,
          c_birth == "FOR",
          time %in% immigration_years_immigrant
        ),
      flow_col = "immigration",
      max_age = max_age
    )
  } else {
    immigration_profile_immigrant <- pooled_migration_profiles$immigrant$immigration
  }

  if (is.null(immigration_profile_immigrant)) {
    immigration_profile_immigrant <- pooled_migration_profiles$immigrant$immigration
    immigration_profile_source_immigrant <- "european_pooled"
  }

  if (is.null(immigration_profile_immigrant)) {
    immigration_profile_immigrant <- build_uniform_flow_profile(max_age = max_age)
    immigration_profile_source_immigrant <- "uniform_fallback"
  }

  if (immigration_profile_source_non_immigrant == "country_specific") {
    immigration_profile_non_immigrant <- build_flow_profile(
      flow_data_subset = immigration_data %>%
        filter(
          geo == geo_code,
          c_birth == "NAT",
          time %in% immigration_years_non_immigrant
        ),
      flow_col = "immigration",
      max_age = max_age
    )
  } else {
    immigration_profile_non_immigrant <- pooled_migration_profiles$non_immigrant$immigration
  }

  if (is.null(immigration_profile_non_immigrant)) {
    immigration_profile_non_immigrant <- pooled_migration_profiles$non_immigrant$immigration
    immigration_profile_source_non_immigrant <- "european_pooled"
  }

  if (is.null(immigration_profile_non_immigrant)) {
    immigration_profile_non_immigrant <- build_uniform_flow_profile(max_age = max_age)
    immigration_profile_source_non_immigrant <- "uniform_fallback"
  }

  if (emigration_profile_source_immigrant == "country_specific") {
    emigration_profile_immigrant <- build_flow_profile(
      flow_data_subset = emigration_data %>%
        filter(
          geo == geo_code,
          c_birth == "FOR",
          time %in% emigration_years_immigrant
        ),
      flow_col = "emigration",
      max_age = max_age
    )
  } else {
    emigration_profile_immigrant <- pooled_migration_profiles$immigrant$emigration
  }

  if (is.null(emigration_profile_immigrant)) {
    emigration_profile_immigrant <- pooled_migration_profiles$immigrant$emigration
    emigration_profile_source_immigrant <- "european_pooled"
  }

  if (is.null(emigration_profile_immigrant)) {
    emigration_profile_immigrant <- build_uniform_flow_profile(max_age = max_age)
    emigration_profile_source_immigrant <- "uniform_fallback"
  }

  if (emigration_profile_source_non_immigrant == "country_specific") {
    emigration_profile_non_immigrant <- build_flow_profile(
      flow_data_subset = emigration_data %>%
        filter(
          geo == geo_code,
          c_birth == "NAT",
          time %in% emigration_years_non_immigrant
        ),
      flow_col = "emigration",
      max_age = max_age
    )
  } else {
    emigration_profile_non_immigrant <- pooled_migration_profiles$non_immigrant$emigration
  }

  if (is.null(emigration_profile_non_immigrant)) {
    emigration_profile_non_immigrant <- pooled_migration_profiles$non_immigrant$emigration
    emigration_profile_source_non_immigrant <- "european_pooled"
  }

  if (is.null(emigration_profile_non_immigrant)) {
    emigration_profile_non_immigrant <- build_uniform_flow_profile(max_age = max_age)
    emigration_profile_source_non_immigrant <- "uniform_fallback"
  }

  projection_results <- map_dfr(
    country_net_migration_rates,
    function(rate_value) {
      project_oasr_time_series(
        population_native_male_start = population_vectors$native_male,
        population_native_female_start = population_vectors$native_female,
        population_foreign_male_start = population_vectors$foreign_male,
        population_foreign_female_start = population_vectors$foreign_female,
        fertility_native = fertility_vectors$native,
        fertility_foreign = fertility_vectors$foreign,
        mortality_male = mortality_vectors$male,
        mortality_female = mortality_vectors$female,
        immigration_profile_immigrant_male = immigration_profile_immigrant$male,
        immigration_profile_immigrant_female = immigration_profile_immigrant$female,
        emigration_profile_immigrant_male = emigration_profile_immigrant$male,
        emigration_profile_immigrant_female = emigration_profile_immigrant$female,
        immigration_profile_non_immigrant_male = immigration_profile_non_immigrant$male,
        immigration_profile_non_immigrant_female = immigration_profile_non_immigrant$female,
        emigration_profile_non_immigrant_male = emigration_profile_non_immigrant$male,
        emigration_profile_non_immigrant_female = emigration_profile_non_immigrant$female,
        net_migration_rate_immigrant = rate_value,
        net_migration_rate_non_immigrant = avg_actual_net_migration_rate_non_immigrant,
        start_year = base_year,
        end_year = end_projection_year,
        sex_ratio_at_birth = sex_ratio_at_birth
      )
    }
  ) %>%
    filter(year >= projection_start_year) %>%
    mutate(
      geo = geo_code,
      country_name = country_name,
      scenario_type = if_else(
        !is.na(avg_actual_net_migration_rate_immigrant) &
          abs(net_migration_rate_immigrant - avg_actual_net_migration_rate_immigrant) < 1e-12,
        "highlighted",
        "regular"
      )
    )

  historical_country <- historical_oasr %>%
    filter(
      geo == geo_code,
      year <= base_year
    ) %>%
    select(year, support_ratio = oasr)

  list(
    projection = projection_results,
    historical = historical_country,
    metadata = tibble(
      geo = geo_code,
      country_name = country_name,
      earliest_historical_year = country_row$earliest_historical_year,
      latest_historical_year = country_row$latest_historical_year,
      baseline_year = base_year,
      projection_start_year = projection_start_year,
      nativity_population_year = nativity_population_year,
      nativity_population_source = country_row$nativity_population_source,
      fertility_year = fertility_year,
      avg_actual_net_migration_rate = avg_actual_net_migration_rate,
      avg_actual_net_migration_rate_immigrant = avg_actual_net_migration_rate_immigrant,
      avg_actual_net_migration_rate_non_immigrant = avg_actual_net_migration_rate_non_immigrant,
      actual_rate_year_start = country_row$actual_rate_year_start_immigrant,
      actual_rate_year_end = country_row$actual_rate_year_end_immigrant,
      actual_rate_year_count = country_row$actual_rate_year_count_immigrant,
      actual_rate_year_start_immigrant = country_row$actual_rate_year_start_immigrant,
      actual_rate_year_end_immigrant = country_row$actual_rate_year_end_immigrant,
      actual_rate_year_count_immigrant = country_row$actual_rate_year_count_immigrant,
      actual_rate_year_start_non_immigrant = country_row$actual_rate_year_start_non_immigrant,
      actual_rate_year_end_non_immigrant = country_row$actual_rate_year_end_non_immigrant,
      actual_rate_year_count_non_immigrant = country_row$actual_rate_year_count_non_immigrant,
      mortality_years_used = paste(mortality_years, collapse = ", "),
      migration_years_used = if_else(
        length(immigration_years_immigrant) > 0,
        paste(immigration_years_immigrant, collapse = ", "),
        "pooled profile"
      ),
      migration_years_used_immigrant = if_else(
        length(immigration_years_immigrant) > 0,
        paste(immigration_years_immigrant, collapse = ", "),
        "pooled profile"
      ),
      migration_years_used_non_immigrant = if_else(
        length(immigration_years_non_immigrant) > 0,
        paste(immigration_years_non_immigrant, collapse = ", "),
        "pooled profile"
      ),
      immigration_years_used_immigrant = if_else(
        length(immigration_years_immigrant) > 0,
        paste(immigration_years_immigrant, collapse = ", "),
        "pooled profile"
      ),
      immigration_years_used_non_immigrant = if_else(
        length(immigration_years_non_immigrant) > 0,
        paste(immigration_years_non_immigrant, collapse = ", "),
        "pooled profile"
      ),
      emigration_years_used_immigrant = if_else(
        length(emigration_years_immigrant) > 0,
        paste(emigration_years_immigrant, collapse = ", "),
        "pooled profile"
      ),
      emigration_years_used_non_immigrant = if_else(
        length(emigration_years_non_immigrant) > 0,
        paste(emigration_years_non_immigrant, collapse = ", "),
        "pooled profile"
      ),
      migration_profile_source = immigration_profile_source_immigrant,
      migration_profile_source_immigrant = immigration_profile_source_immigrant,
      migration_profile_source_non_immigrant = immigration_profile_source_non_immigrant,
      immigration_profile_source_immigrant = immigration_profile_source_immigrant,
      immigration_profile_source_non_immigrant = immigration_profile_source_non_immigrant,
      emigration_profile_source_immigrant = emigration_profile_source_immigrant,
      emigration_profile_source_non_immigrant = emigration_profile_source_non_immigrant
    ),
    simulation_inputs = list(
      population_native_male_start = population_vectors$native_male,
      population_native_female_start = population_vectors$native_female,
      population_foreign_male_start = population_vectors$foreign_male,
      population_foreign_female_start = population_vectors$foreign_female,
      fertility_native = fertility_vectors$native,
      fertility_foreign = fertility_vectors$foreign,
      mortality_male = mortality_vectors$male,
      mortality_female = mortality_vectors$female,
      immigration_profile_immigrant_male = immigration_profile_immigrant$male,
      immigration_profile_immigrant_female = immigration_profile_immigrant$female,
      emigration_profile_immigrant_male = emigration_profile_immigrant$male,
      emigration_profile_immigrant_female = emigration_profile_immigrant$female,
      immigration_profile_non_immigrant_male = immigration_profile_non_immigrant$male,
      immigration_profile_non_immigrant_female = immigration_profile_non_immigrant$female,
      emigration_profile_non_immigrant_male = emigration_profile_non_immigrant$male,
      emigration_profile_non_immigrant_female = emigration_profile_non_immigrant$female,
      net_migration_rate_non_immigrant = avg_actual_net_migration_rate_non_immigrant,
      start_year = base_year,
      end_year = end_projection_year,
      sex_ratio_at_birth = sex_ratio_at_birth
    )
  )
}

# ##############################################################################
# ############################ DATA PREPARATION ###############################
# ##############################################################################

# download and harmonize eurostat datasets
historical_population_raw <- get_eurostat(
  id = "demo_pjanbroad",
  time_format = "num",
  filters = list(
    sex = "T",
    unit = "NR",
    age = c("Y15-64", "Y_GE65")
  )
) %>%
  harmonize_time_column()

population_age_sex_raw <- get_eurostat(
  id = "demo_pjan",
  time_format = "num",
  filters = list(
    sex = c("M", "F"),
    unit = "NR",
    time = recent_year_floor:as.integer(format(Sys.Date(), "%Y"))
  )
) %>%
  harmonize_time_column()

population_nativity_age_sex_raw <- get_eurostat(
  id = "migr_pop4ctb",
  time_format = "num",
  filters = list(
    sex = c("M", "F"),
    c_birth = c("NAT", "FOR"),
    unit = "NR",
    time = recent_year_floor:as.integer(format(Sys.Date(), "%Y"))
  )
) %>%
  harmonize_time_column()

births_by_mother_birthplace_raw <- get_eurostat(
  id = "demo_facbc",
  time_format = "num",
  filters = list(
    c_birth = c("NAT", "FOR"),
    age = paste0("Y", 15:49),
    unit = "NR",
    time = recent_year_floor:as.integer(format(Sys.Date(), "%Y"))
  )
) %>%
  harmonize_time_column()

mortality_deaths_raw <- get_eurostat(
  id = "demo_magec",
  time_format = "num",
  filters = list(
    sex = c("M", "F"),
    unit = "NR",
    time = recent_year_floor:as.integer(format(Sys.Date(), "%Y"))
  )
) %>%
  harmonize_time_column()

immigration_by_age_sex_raw <- get_eurostat(
  id = "migr_imm4ctb",
  time_format = "num",
  filters = list(
    sex = c("M", "F"),
    c_birth = c("NAT", "FOR"),
    unit = "NR",
    time = recent_year_floor:as.integer(format(Sys.Date(), "%Y"))
  )
) %>%
  harmonize_time_column()

# download nativity-specific immigration totals for rate calibration
immigration_totals_nativity_raw <- get_eurostat(
  id = "migr_imm4ctb",
  time_format = "num",
  filters = list(
    sex = "T",
    age = "TOTAL",
    c_birth = c("NAT", "FOR"),
    unit = "NR",
    time = recent_year_floor:as.integer(format(Sys.Date(), "%Y"))
  )
) %>%
  harmonize_time_column()

emigration_by_age_sex_raw <- get_eurostat(
  id = "migr_emi4ctb",
  time_format = "num",
  filters = list(
    sex = c("M", "F"),
    c_birth = c("NAT", "FOR"),
    unit = "NR",
    time = recent_year_floor:as.integer(format(Sys.Date(), "%Y"))
  )
) %>%
  harmonize_time_column()

# download nativity-specific emigration totals for rate calibration
emigration_totals_nativity_raw <- get_eurostat(
  id = "migr_emi4ctb",
  time_format = "num",
  filters = list(
    sex = "T",
    age = "TOTAL",
    c_birth = c("NAT", "FOR"),
    unit = "NR",
    time = recent_year_floor:as.integer(format(Sys.Date(), "%Y"))
  )
) %>%
  harmonize_time_column()

# clean historical data and compute annual old-age support ratios
historical_oasr_long <- historical_population_raw %>%
  filter(
    !is.na(values),
    age %in% c("Y15-64", "Y_GE65")
  ) %>%
  transmute(
    geo,
    year = time,
    age,
    population = as.numeric(values)
  )

assert_unique_by_keys(
  data = historical_oasr_long,
  key_cols = c("geo", "year", "age"),
  dataset_label = "demo_pjanbroad"
)

historical_oasr <- historical_oasr_long %>%
  select(
    geo,
    year,
    age,
    values = population
  ) %>%
  pivot_wider(names_from = age, values_from = values) %>%
  filter(!is.na(`Y15-64`), !is.na(Y_GE65), Y_GE65 > 0) %>%
  mutate(oasr = `Y15-64` / Y_GE65)

# clean and standardize population by age and sex
population_age_sex_long <- population_age_sex_raw %>%
  mutate(age_num = parse_age_code(age, max_age = max_age)) %>%
  filter(
    !is.na(values),
    !is.na(age_num),
    sex %in% c("M", "F")
  ) %>%
  transmute(
    geo,
    time,
    sex,
    age,
    age_num,
    population = as.numeric(values)
  )

assert_unique_by_keys(
  data = population_age_sex_long,
  key_cols = c("geo", "time", "sex", "age"),
  dataset_label = "demo_pjan"
)

population_age_sex_long <- resolve_age_num_overlap(
  data = population_age_sex_long,
  key_cols = c("geo", "time", "sex", "age_num"),
  dataset_label = "demo_pjan"
)

assert_no_age_num_overlap(
  data = population_age_sex_long,
  key_cols = c("geo", "time", "sex", "age_num"),
  dataset_label = "demo_pjan"
)

population_age_sex <- population_age_sex_long %>%
  select(
    geo,
    time,
    sex,
    age_num,
    population
  ) %>%
  group_by(geo, time, sex, age_num) %>%
  summarize(population = sum(population, na.rm = TRUE), .groups = "drop")

# clean and standardize nativity-specific population by age and sex
population_nativity_age_sex_long <- population_nativity_age_sex_raw %>%
  mutate(age_num = parse_age_code(age, max_age = max_age)) %>%
  filter(
    !is.na(values),
    !is.na(age_num),
    sex %in% c("M", "F"),
    c_birth %in% c("NAT", "FOR")
  ) %>%
  transmute(
    geo,
    time,
    sex,
    c_birth,
    age,
    age_num,
    population = as.numeric(values)
  )

assert_unique_by_keys(
  data = population_nativity_age_sex_long,
  key_cols = c("geo", "time", "sex", "c_birth", "age"),
  dataset_label = "migr_pop4ctb"
)

population_nativity_age_sex_long <- resolve_age_num_overlap(
  data = population_nativity_age_sex_long,
  key_cols = c("geo", "time", "sex", "c_birth", "age_num"),
  dataset_label = "migr_pop4ctb"
)

assert_no_age_num_overlap(
  data = population_nativity_age_sex_long,
  key_cols = c("geo", "time", "sex", "c_birth", "age_num"),
  dataset_label = "migr_pop4ctb"
)

population_nativity_age_sex <- population_nativity_age_sex_long %>%
  select(
    geo,
    time,
    sex,
    c_birth,
    age_num,
    population
  ) %>%
  group_by(geo, time, sex, c_birth, age_num) %>%
  summarize(population = sum(population, na.rm = TRUE), .groups = "drop")

# estimate germany nativity split in 2020 with official destatis totals and eurostat age profile
download.file(
  url = destatis_population_totals_url,
  destfile = destatis_population_totals_file,
  mode = "wb",
  quiet = TRUE
)

destatis_population_totals <- suppressWarnings(
  read_delim(
    file = destatis_population_totals_file,
    delim = ";",
    skip = 8,
    col_names = FALSE,
    locale = locale(encoding = "Latin1"),
    col_types = cols(.default = col_character()),
    na = c("-", "/", ""),
    show_col_types = FALSE
  )
) %>%
  transmute(
    year_label = str_trim(X1),
    german_male = suppressWarnings(as.numeric(X2)),
    german_female = suppressWarnings(as.numeric(X3)),
    foreign_male = suppressWarnings(as.numeric(X5)),
    foreign_female = suppressWarnings(as.numeric(X6))
  ) %>%
  filter(str_detect(year_label, "^[0-9]{4}$")) %>%
  mutate(
    time = as.integer(year_label)
  ) %>%
  select(
    time,
    german_male,
    german_female,
    foreign_male,
    foreign_female
  )

de_totals_2020 <- destatis_population_totals %>%
  filter(time == historical_cutoff_year) %>%
  slice_head(n = 1)

if (nrow(de_totals_2020) == 0) {
  stop("missing destatis totals for germany in 2020 from table 12411-0040")
}

de_profile_reference_year <- historical_cutoff_year + 1

de_nativity_age_profile <- population_nativity_age_sex %>%
  filter(
    geo == "DE",
    time == de_profile_reference_year,
    sex %in% c("M", "F"),
    c_birth %in% c("NAT", "FOR")
  ) %>%
  complete(
    sex = c("M", "F"),
    c_birth = c("NAT", "FOR"),
    age_num = 0:max_age,
    fill = list(population = 0)
  ) %>%
  group_by(sex, c_birth) %>%
  mutate(
    profile_share = population / sum(population, na.rm = TRUE),
    profile_share = if_else(
      is.finite(profile_share),
      profile_share,
      1 / (max_age + 1)
    )
  ) %>%
  ungroup() %>%
  select(
    sex,
    c_birth,
    age_num,
    profile_share
  )

if (nrow(de_nativity_age_profile) == 0) {
  stop("missing eurostat nativity age profile for germany in 2021")
}

de_totals_2020_long <- tibble::tibble(
  sex = c("M", "F", "M", "F"),
  c_birth = c("NAT", "NAT", "FOR", "FOR"),
  nativity_total = c(
    de_totals_2020$german_male[[1]],
    de_totals_2020$german_female[[1]],
    de_totals_2020$foreign_male[[1]],
    de_totals_2020$foreign_female[[1]]
  )
)

# use nationality totals as a proxy for nativity totals for germany in 2020
de_nativity_estimated_2020 <- de_nativity_age_profile %>%
  left_join(
    de_totals_2020_long,
    by = c("sex", "c_birth")
  ) %>%
  mutate(
    population = profile_share * nativity_total
  ) %>%
  transmute(
    geo = "DE",
    time = historical_cutoff_year,
    sex,
    c_birth,
    age_num,
    population
  )

population_nativity_age_sex <- population_nativity_age_sex %>%
  anti_join(
    de_nativity_estimated_2020 %>%
      select(geo, time, sex, c_birth, age_num),
    by = c("geo", "time", "sex", "c_birth", "age_num")
  ) %>%
  bind_rows(de_nativity_estimated_2020)

# clean and standardize births by mother's nativity and age
births_by_mother_birthplace_long <- births_by_mother_birthplace_raw %>%
  mutate(age_num = parse_age_code(age, max_age = max_age)) %>%
  filter(
    !is.na(values),
    !is.na(age_num),
    c_birth %in% c("NAT", "FOR"),
    age_num >= 15,
    age_num <= 49
  ) %>%
  transmute(
    geo,
    time,
    c_birth,
    age,
    age_num,
    births = as.numeric(values)
  )

assert_unique_by_keys(
  data = births_by_mother_birthplace_long,
  key_cols = c("geo", "time", "c_birth", "age"),
  dataset_label = "demo_facbc"
)

births_by_mother_birthplace_long <- resolve_age_num_overlap(
  data = births_by_mother_birthplace_long,
  key_cols = c("geo", "time", "c_birth", "age_num"),
  dataset_label = "demo_facbc"
)

assert_no_age_num_overlap(
  data = births_by_mother_birthplace_long,
  key_cols = c("geo", "time", "c_birth", "age_num"),
  dataset_label = "demo_facbc"
)

births_by_mother_birthplace <- births_by_mother_birthplace_long %>%
  select(
    geo,
    time,
    c_birth,
    age_num,
    births
  ) %>%
  group_by(geo, time, c_birth, age_num) %>%
  summarize(births = sum(births, na.rm = TRUE), .groups = "drop")

# compute nativity-specific asfr from births and female exposures
fertility_age_specific <- births_by_mother_birthplace %>%
  full_join(
    population_nativity_age_sex %>%
      filter(
        sex == "F",
        age_num >= 15,
        age_num <= 49
      ) %>%
      group_by(geo, time, c_birth, age_num) %>%
      summarize(population = sum(population, na.rm = TRUE), .groups = "drop"),
    by = c("geo", "time", "c_birth", "age_num")
  ) %>%
  mutate(
    births = replace_na(births, 0),
    population = replace_na(population, 0),
    asfr = if_else(population > 0, births / population, NA_real_)
  ) %>%
  select(geo, time, c_birth, age_num, asfr)

# clean and standardize deaths by age and sex
mortality_deaths_long <- mortality_deaths_raw %>%
  mutate(age_num = parse_age_code(age, max_age = max_age)) %>%
  filter(
    !is.na(values),
    !is.na(age_num),
    sex %in% c("M", "F")
  ) %>%
  transmute(
    geo,
    time,
    sex,
    age,
    age_num,
    deaths = as.numeric(values)
  )

assert_unique_by_keys(
  data = mortality_deaths_long,
  key_cols = c("geo", "time", "sex", "age"),
  dataset_label = "demo_magec"
)

mortality_deaths_long <- resolve_age_num_overlap(
  data = mortality_deaths_long,
  key_cols = c("geo", "time", "sex", "age_num"),
  dataset_label = "demo_magec"
)

assert_no_age_num_overlap(
  data = mortality_deaths_long,
  key_cols = c("geo", "time", "sex", "age_num"),
  dataset_label = "demo_magec"
)

mortality_deaths <- mortality_deaths_long %>%
  select(
    geo,
    time,
    sex,
    age_num,
    deaths
  ) %>%
  group_by(geo, time, sex, age_num) %>%
  summarize(deaths = sum(deaths, na.rm = TRUE), .groups = "drop")

# clean and standardize immigration flows by age, sex, and nativity
# note: prefer COMPLET age definition; fallback to REACH when COMPLET is unavailable
immigration_by_age_sex_long <- immigration_by_age_sex_raw %>%
  mutate(age_num = parse_age_code(age, max_age = max_age)) %>%
  filter(
    !is.na(values),
    !is.na(age_num),
    sex %in% c("M", "F"),
    c_birth %in% c("NAT", "FOR")
  ) %>%
  transmute(
    geo,
    time,
    sex,
    c_birth,
    age,
    agedef,
    age_num,
    immigration = as.numeric(values)
  )

assert_unique_by_keys(
  data = immigration_by_age_sex_long,
  key_cols = c("geo", "time", "sex", "c_birth", "agedef", "age"),
  dataset_label = "migr_imm4ctb"
)

immigration_by_age_sex_long <- resolve_age_num_overlap(
  data = immigration_by_age_sex_long,
  key_cols = c("geo", "time", "sex", "c_birth", "agedef", "age_num"),
  dataset_label = "migr_imm4ctb"
)

assert_no_age_num_overlap(
  data = immigration_by_age_sex_long,
  key_cols = c("geo", "time", "sex", "c_birth", "agedef", "age_num"),
  dataset_label = "migr_imm4ctb"
)

immigration_by_age_sex <- resolve_agedef_series(
  data = immigration_by_age_sex_long %>%
    select(
      geo,
      time,
      sex,
      c_birth,
      agedef,
      age_num,
      immigration
    ),
  value_col = "immigration",
  preferred_agedef = "COMPLET"
) %>%
  rename(
    immigration = value
  )

# clean and standardize emigration flows by age, sex, and nativity
# note: prefer COMPLET age definition; fallback to REACH when COMPLET is unavailable
emigration_by_age_sex_long <- emigration_by_age_sex_raw %>%
  mutate(age_num = parse_age_code(age, max_age = max_age)) %>%
  filter(
    !is.na(values),
    !is.na(age_num),
    sex %in% c("M", "F"),
    c_birth %in% c("NAT", "FOR")
  ) %>%
  transmute(
    geo,
    time,
    sex,
    c_birth,
    age,
    agedef,
    age_num,
    emigration = as.numeric(values)
  )

assert_unique_by_keys(
  data = emigration_by_age_sex_long,
  key_cols = c("geo", "time", "sex", "c_birth", "agedef", "age"),
  dataset_label = "migr_emi4ctb"
)

emigration_by_age_sex_long <- resolve_age_num_overlap(
  data = emigration_by_age_sex_long,
  key_cols = c("geo", "time", "sex", "c_birth", "agedef", "age_num"),
  dataset_label = "migr_emi4ctb"
)

assert_no_age_num_overlap(
  data = emigration_by_age_sex_long,
  key_cols = c("geo", "time", "sex", "c_birth", "agedef", "age_num"),
  dataset_label = "migr_emi4ctb"
)

emigration_by_age_sex <- resolve_agedef_series(
  data = emigration_by_age_sex_long %>%
    select(
      geo,
      time,
      sex,
      c_birth,
      agedef,
      age_num,
      emigration
    ),
  value_col = "emigration",
  preferred_agedef = "COMPLET"
) %>%
  rename(
    emigration = value
  )

# clean and standardize nativity-specific immigration totals for rate calibration
# note: use total flows instead of age-sex flows to maximize year coverage
immigration_totals_nativity <- immigration_totals_nativity_raw %>%
  filter(
    !is.na(values),
    c_birth %in% c("NAT", "FOR")
  ) %>%
  transmute(
    geo,
    time,
    c_birth,
    agedef,
    immigration_total = as.numeric(values)
  )

assert_unique_by_keys(
  data = immigration_totals_nativity,
  key_cols = c("geo", "time", "c_birth", "agedef"),
  dataset_label = "migr_imm4ctb_totals"
)

immigration_totals_nativity <- immigration_totals_nativity %>%
  group_by(geo, time, c_birth) %>%
  summarize(
    immigration_total = case_when(
      any(agedef == "COMPLET") ~ sum(immigration_total[agedef == "COMPLET"], na.rm = TRUE),
      any(agedef == "REACH") ~ sum(immigration_total[agedef == "REACH"], na.rm = TRUE),
      TRUE ~ sum(immigration_total, na.rm = TRUE)
    ),
    .groups = "drop"
  )

# clean and standardize nativity-specific emigration totals for rate calibration
# note: use total flows instead of age-sex flows to maximize year coverage
emigration_totals_nativity <- emigration_totals_nativity_raw %>%
  filter(
    !is.na(values),
    c_birth %in% c("NAT", "FOR")
  ) %>%
  transmute(
    geo,
    time,
    c_birth,
    agedef,
    emigration_total = as.numeric(values)
  )

assert_unique_by_keys(
  data = emigration_totals_nativity,
  key_cols = c("geo", "time", "c_birth", "agedef"),
  dataset_label = "migr_emi4ctb_totals"
)

emigration_totals_nativity <- emigration_totals_nativity %>%
  group_by(geo, time, c_birth) %>%
  summarize(
    emigration_total = case_when(
      any(agedef == "COMPLET") ~ sum(emigration_total[agedef == "COMPLET"], na.rm = TRUE),
      any(agedef == "REACH") ~ sum(emigration_total[agedef == "REACH"], na.rm = TRUE),
      TRUE ~ sum(emigration_total, na.rm = TRUE)
    ),
    .groups = "drop"
  )

# compute nativity-specific net migration rates as a share of total population
# note: rates use total nativity flows while profiles use age-sex flows
net_migration_rate_actual_eurostat <- immigration_totals_nativity %>%
  inner_join(
    emigration_totals_nativity,
    by = c("geo", "time", "c_birth")
  ) %>%
  left_join(
    population_age_sex %>%
      group_by(geo, time) %>%
      summarize(
        population_total = sum(population, na.rm = TRUE),
        .groups = "drop"
      ),
    by = c("geo", "time")
  ) %>%
  mutate(
    net_migration = immigration_total - emigration_total,
    net_migration_rate = if_else(
      population_total > 0,
      net_migration / population_total,
      NA_real_
    )
  ) %>%
  select(
    geo,
    time,
    c_birth,
    net_migration_rate
  ) %>%
  pivot_wider(
    names_from = c_birth,
    values_from = net_migration_rate
  ) %>%
  transmute(
    geo,
    time,
    net_migration_rate_immigrant_actual = FOR,
    net_migration_rate_non_immigrant_actual = NAT,
    net_migration_rate_global_actual = FOR + NAT
  )

# build availability tables by country-year
population_availability <- population_age_sex %>%
  group_by(geo, time) %>%
  summarize(
    n_sex = n_distinct(sex),
    n_age = n_distinct(age_num),
    .groups = "drop"
  )

fertility_availability <- fertility_age_specific %>%
  filter(!is.na(asfr)) %>%
  group_by(geo, time, c_birth) %>%
  summarize(
    n_age = n_distinct(age_num),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = c_birth,
    values_from = n_age,
    names_prefix = "n_age_",
    values_fill = 0
  )

nativity_population_availability <- population_nativity_age_sex %>%
  group_by(geo, time, sex, c_birth) %>%
  summarize(
    n_age = n_distinct(age_num),
    .groups = "drop"
  ) %>%
  group_by(geo, time) %>%
  summarize(
    n_sex = n_distinct(sex),
    n_groups = n_distinct(c_birth),
    min_age_cells = min(n_age, na.rm = TRUE),
    .groups = "drop"
  )

mortality_availability <- mortality_deaths %>%
  group_by(geo, time) %>%
  summarize(
    n_sex = n_distinct(sex),
    n_age = n_distinct(age_num),
    .groups = "drop"
  )

immigration_availability_immigrant <- immigration_by_age_sex %>%
  filter(c_birth == "FOR") %>%
  group_by(geo, time) %>%
  summarize(
    n_sex = n_distinct(sex),
    n_age = n_distinct(age_num),
    .groups = "drop"
  )

immigration_availability_non_immigrant <- immigration_by_age_sex %>%
  filter(c_birth == "NAT") %>%
  group_by(geo, time) %>%
  summarize(
    n_sex = n_distinct(sex),
    n_age = n_distinct(age_num),
    .groups = "drop"
  )

emigration_availability_immigrant <- emigration_by_age_sex %>%
  filter(c_birth == "FOR") %>%
  group_by(geo, time) %>%
  summarize(
    n_sex = n_distinct(sex),
    n_age = n_distinct(age_num),
    .groups = "drop"
  )

emigration_availability_non_immigrant <- emigration_by_age_sex %>%
  filter(c_birth == "NAT") %>%
  group_by(geo, time) %>%
  summarize(
    n_sex = n_distinct(sex),
    n_age = n_distinct(age_num),
    .groups = "drop"
  )

# compute total country population by year
country_population_by_year <- population_age_sex %>%
  group_by(geo, time) %>%
  summarize(
    population_total = sum(population, na.rm = TRUE),
    .groups = "drop"
  )

# source: https://www.ons.gov.uk/peoplepopulationandcommunity/populationandmigration/internationalmigration/datasets/longterminternationalimmigrationemigrationandnetmigrationflowsprovisional
# build uk british/non-british net migration rates from ons table 1
download.file(
  url = uk_ltim_ons_url,
  destfile = uk_ltim_ons_file,
  mode = "wb",
  quiet = TRUE
)

uk_ons_table_1 <- read_excel(
  path = uk_ltim_ons_file,
  sheet = "1",
  col_names = FALSE
)

uk_ons_migration_flows <- uk_ons_table_1 %>%
  transmute(
    flow = str_trim(as.character(...1)),
    period = str_squish(as.character(...2)),
    all_nationalities = suppressWarnings(as.numeric(...3)),
    british = suppressWarnings(as.numeric(...4))
  ) %>%
  filter(
    flow %in% c("Immigration", "Emigration"),
    str_detect(period, "^YE\\s")
  ) %>%
  mutate(
    period_month = str_extract(period, "(?<=YE\\s)\\w+"),
    time = parse_ons_ye_year(period),
    non_british = all_nationalities - british
  ) %>%
  filter(
    period_month == "Jun",
    !is.na(time),
    !is.na(all_nationalities),
    !is.na(british)
  ) %>%
  transmute(
    time,
    flow,
    british,
    non_british
  ) %>%
  pivot_longer(
    cols = c(british, non_british),
    names_to = "group_name",
    values_to = "flow_value"
  ) %>%
  mutate(
    c_birth = if_else(group_name == "non_british", "FOR", "NAT")
  ) %>%
  select(
    time,
    c_birth,
    flow,
    flow_value
  ) %>%
  pivot_wider(
    names_from = flow,
    values_from = flow_value
  )

net_migration_rate_actual_uk <- uk_ons_migration_flows %>%
  left_join(
    country_population_by_year %>%
      filter(geo == "UK"),
    by = "time"
  ) %>%
  mutate(
    net_migration = Immigration - Emigration,
    net_migration_rate = if_else(
      population_total > 0,
      net_migration / population_total,
      NA_real_
    )
  ) %>%
  select(
    time,
    c_birth,
    net_migration_rate
  ) %>%
  pivot_wider(
    names_from = c_birth,
    values_from = net_migration_rate
  ) %>%
  transmute(
    geo = "UK",
    time,
    net_migration_rate_immigrant_actual = FOR,
    net_migration_rate_non_immigrant_actual = NAT,
    net_migration_rate_global_actual = FOR + NAT
  )

# combine eurostat rates with uk-specific ons rates
net_migration_rate_actual <- net_migration_rate_actual_eurostat %>%
  filter(geo != "UK") %>%
  bind_rows(net_migration_rate_actual_uk)

# ##############################################################################
# ############################ COUNTRY SELECTION ###############################
# ##############################################################################

# identify candidate countries from historical data
candidate_geos <- historical_oasr %>%
  distinct(geo) %>%
  pull(geo) %>%
  keep(~ str_detect(.x, "^[A-Z]{2}$"))

candidate_geos <- intersect(candidate_geos, eu_uk_geos)

# build a baseline country summary with earliest and latest historical years
country_summary <- historical_oasr %>%
  filter(geo %in% candidate_geos) %>%
  group_by(geo) %>%
  summarize(
    earliest_historical_year = min(year, na.rm = TRUE),
    latest_historical_year = max(year, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    country_name = suppressWarnings(countrycode(geo, "eurostat", "country.name.en")),
    country_name = if_else(geo == "UK", "United Kingdom", country_name)
  ) %>%
  left_join(
    country_population_by_year %>%
      rename(
        latest_historical_year = time,
        latest_total_population = population_total
      ),
    by = c("geo", "latest_historical_year")
  )

# compute average actual immigrant net migration rates over recent years
actual_net_migration_summary_immigrant <- country_summary %>%
  select(geo, latest_historical_year) %>%
  left_join(net_migration_rate_actual, by = "geo") %>%
  filter(
    !is.na(net_migration_rate_immigrant_actual),
    time <= latest_historical_year
  ) %>%
  group_by(geo, latest_historical_year) %>%
  arrange(time, .by_group = TRUE) %>%
  slice_tail(n = actual_rate_lookback_years_immigrant) %>%
  summarize(
    avg_actual_net_migration_rate_immigrant = mean(net_migration_rate_immigrant_actual, na.rm = TRUE),
    actual_rate_year_start_immigrant = min(time, na.rm = TRUE),
    actual_rate_year_end_immigrant = max(time, na.rm = TRUE),
    actual_rate_year_count_immigrant = n(),
    .groups = "drop"
  )

# compute average actual non-immigrant net migration rates over recent years
actual_net_migration_summary_non_immigrant <- country_summary %>%
  select(geo, latest_historical_year) %>%
  left_join(net_migration_rate_actual, by = "geo") %>%
  filter(
    !is.na(net_migration_rate_non_immigrant_actual),
    time <= latest_historical_year
  ) %>%
  group_by(geo, latest_historical_year) %>%
  arrange(time, .by_group = TRUE) %>%
  slice_tail(n = actual_rate_lookback_years_non_immigrant) %>%
  summarize(
    avg_actual_net_migration_rate_non_immigrant = mean(net_migration_rate_non_immigrant_actual, na.rm = TRUE),
    actual_rate_year_start_non_immigrant = min(time, na.rm = TRUE),
    actual_rate_year_end_non_immigrant = max(time, na.rm = TRUE),
    actual_rate_year_count_non_immigrant = n(),
    .groups = "drop"
  )

country_summary <- country_summary %>%
  left_join(
    actual_net_migration_summary_immigrant,
    by = c("geo", "latest_historical_year")
  ) %>%
  left_join(
    actual_net_migration_summary_non_immigrant,
    by = c("geo", "latest_historical_year")
  ) %>%
  mutate(
    avg_actual_net_migration_rate = avg_actual_net_migration_rate_immigrant,
    actual_rate_year_start = actual_rate_year_start_immigrant,
    actual_rate_year_end = actual_rate_year_end_immigrant,
    actual_rate_year_count = actual_rate_year_count_immigrant
  )

# add component years and inclusion flags
country_summary <- country_summary %>%
  rowwise() %>%
  mutate(
    baseline_year = if_else(
      geo == "UK",
      pmin(latest_historical_year, uk_historical_last_year),
      pmin(latest_historical_year, historical_cutoff_year)
    ),
    projection_start_year = if_else(
      geo == "UK",
      uk_projection_start_year,
      projection_start_year_default
    ),
    has_population_at_baseline_year = any(
      population_availability$geo == geo &
        population_availability$time == baseline_year &
        population_availability$n_sex == 2 &
        population_availability$n_age >= minimum_age_cells
    ),
    nativity_population_year = nativity_population_availability %>%
      filter(
        geo == .env$geo,
        time <= baseline_year,
        time >= baseline_year - lookback_years,
        n_sex == 2,
        n_groups == 2,
        min_age_cells >= minimum_age_cells
      ) %>%
      pull(time) %>%
      safe_latest_year(),
    fertility_year = fertility_availability %>%
      filter(
        geo == .env$geo,
        time <= latest_historical_year,
        time >= latest_historical_year - lookback_years,
        n_age_NAT >= minimum_fertility_ages,
        n_age_FOR >= minimum_fertility_ages
      ) %>%
      pull(time) %>%
      safe_latest_year(),
    mortality_year = mortality_availability %>%
      filter(
        geo == .env$geo,
        time <= latest_historical_year,
        time >= latest_historical_year - lookback_years,
        n_sex == 2,
        n_age >= minimum_age_cells
      ) %>%
      pull(time) %>%
      safe_latest_year(),
    migration_profile_year_immigrant = immigration_availability_immigrant %>%
      filter(
        geo == .env$geo,
        time <= latest_historical_year,
        time >= latest_historical_year - lookback_years,
        n_sex == 2,
        n_age >= minimum_age_cells
      ) %>%
      pull(time) %>%
      safe_latest_year(),
    migration_profile_year_non_immigrant = immigration_availability_non_immigrant %>%
      filter(
        geo == .env$geo,
        time <= latest_historical_year,
        time >= latest_historical_year - lookback_years,
        n_sex == 2,
        n_age >= minimum_age_cells
      ) %>%
      pull(time) %>%
      safe_latest_year(),
    emigration_profile_year_immigrant = emigration_availability_immigrant %>%
      filter(
        geo == .env$geo,
        time <= latest_historical_year,
        time >= latest_historical_year - lookback_years,
        n_sex == 2,
        n_age >= minimum_age_cells
      ) %>%
      pull(time) %>%
      safe_latest_year(),
    emigration_profile_year_non_immigrant = emigration_availability_non_immigrant %>%
      filter(
        geo == .env$geo,
        time <= latest_historical_year,
        time >= latest_historical_year - lookback_years,
        n_sex == 2,
        n_age >= minimum_age_cells
      ) %>%
      pull(time) %>%
      safe_latest_year(),
    include_country = has_population_at_baseline_year &
      baseline_year + 1 == projection_start_year &
      !is.na(latest_total_population) &
      !is.na(nativity_population_year) &
      !is.na(fertility_year) &
      !is.na(mortality_year) &
      !is.na(avg_actual_net_migration_rate_immigrant) &
      !is.na(avg_actual_net_migration_rate_non_immigrant) &
      geo != "IE"
  ) %>%
  ungroup() %>%
  mutate(
    nativity_population_source = if_else(
      geo == "DE" & nativity_population_year == historical_cutoff_year,
      "destatis_12411_0040_eurostat_profile_2021",
      "eurostat_migr_pop4ctb"
    ),
    migration_profile_source_immigrant = if_else(
      is.na(migration_profile_year_immigrant),
      "european_pooled",
      "country_specific"
    ),
    migration_profile_source_non_immigrant = if_else(
      is.na(migration_profile_year_non_immigrant),
      "european_pooled",
      "country_specific"
    ),
    immigration_profile_source_immigrant = migration_profile_source_immigrant,
    immigration_profile_source_non_immigrant = migration_profile_source_non_immigrant,
    emigration_profile_source_immigrant = if_else(
      is.na(emigration_profile_year_immigrant),
      "european_pooled",
      "country_specific"
    ),
    emigration_profile_source_non_immigrant = if_else(
      is.na(emigration_profile_year_non_immigrant),
      "european_pooled",
      "country_specific"
    ),
    migration_profile_source = migration_profile_source_immigrant
  )

# build data-availability summary for immigrant and non-immigrant rates
country_rate_availability <- country_summary %>%
  select(geo, latest_historical_year) %>%
  left_join(net_migration_rate_actual, by = "geo") %>%
  filter(time <= latest_historical_year) %>%
  group_by(geo, latest_historical_year) %>%
  summarize(
    available_year_count_immigrant = sum(!is.na(net_migration_rate_immigrant_actual)),
    available_year_start_immigrant = if_else(
      any(!is.na(net_migration_rate_immigrant_actual)),
      min(time[!is.na(net_migration_rate_immigrant_actual)], na.rm = TRUE),
      NA_real_
    ),
    available_year_end_immigrant = if_else(
      any(!is.na(net_migration_rate_immigrant_actual)),
      max(time[!is.na(net_migration_rate_immigrant_actual)], na.rm = TRUE),
      NA_real_
    ),
    available_year_count_non_immigrant = sum(!is.na(net_migration_rate_non_immigrant_actual)),
    available_year_start_non_immigrant = if_else(
      any(!is.na(net_migration_rate_non_immigrant_actual)),
      min(time[!is.na(net_migration_rate_non_immigrant_actual)], na.rm = TRUE),
      NA_real_
    ),
    available_year_end_non_immigrant = if_else(
      any(!is.na(net_migration_rate_non_immigrant_actual)),
      max(time[!is.na(net_migration_rate_non_immigrant_actual)], na.rm = TRUE),
      NA_real_
    ),
    .groups = "drop"
  )

country_summary <- country_summary %>%
  left_join(
    country_rate_availability,
    by = c("geo", "latest_historical_year")
  )

# build list-columns with years used for component estimation
country_summary <- country_summary %>%
  rowwise() %>%
  mutate(
    mortality_years = list(
      get_recent_component_years(
        availability_data = mortality_availability,
        geo_code = geo,
        latest_hist_year = latest_historical_year,
        lookback_years = lookback_years,
        max_years = max_years_for_mortality
      )
    ),
    immigration_years_immigrant = list(
      get_recent_component_years(
        availability_data = immigration_availability_immigrant,
        geo_code = geo,
        latest_hist_year = latest_historical_year,
        lookback_years = lookback_years,
        max_years = max_years_for_migration_profiles
      )
    ),
    immigration_years_non_immigrant = list(
      get_recent_component_years(
        availability_data = immigration_availability_non_immigrant,
        geo_code = geo,
        latest_hist_year = latest_historical_year,
        lookback_years = lookback_years,
        max_years = max_years_for_migration_profiles
      )
    ),
    emigration_years_immigrant = list(
      get_recent_component_years(
        availability_data = emigration_availability_immigrant,
        geo_code = geo,
        latest_hist_year = latest_historical_year,
        lookback_years = lookback_years,
        max_years = max_years_for_migration_profiles
      )
    ),
    emigration_years_non_immigrant = list(
      get_recent_component_years(
        availability_data = emigration_availability_non_immigrant,
        geo_code = geo,
        latest_hist_year = latest_historical_year,
        lookback_years = lookback_years,
        max_years = max_years_for_migration_profiles
      )
    )
  ) %>%
  ungroup()

# build pooled european migration profiles for fallback use
pooled_immigration_years_immigrant <- immigration_availability_immigrant %>%
  filter(
    n_sex == 2,
    n_age >= minimum_age_cells
  ) %>%
  arrange(time) %>%
  pull(time) %>%
  unique() %>%
  tail(max_years_for_migration_profiles)

pooled_immigration_years_non_immigrant <- immigration_availability_non_immigrant %>%
  filter(
    n_sex == 2,
    n_age >= minimum_age_cells
  ) %>%
  arrange(time) %>%
  pull(time) %>%
  unique() %>%
  tail(max_years_for_migration_profiles)

pooled_emigration_years_immigrant <- emigration_availability_immigrant %>%
  filter(
    n_sex == 2,
    n_age >= minimum_age_cells
  ) %>%
  arrange(time) %>%
  pull(time) %>%
  unique() %>%
  tail(max_years_for_migration_profiles)

pooled_emigration_years_non_immigrant <- emigration_availability_non_immigrant %>%
  filter(
    n_sex == 2,
    n_age >= minimum_age_cells
  ) %>%
  arrange(time) %>%
  pull(time) %>%
  unique() %>%
  tail(max_years_for_migration_profiles)

pooled_immigration_profile_immigrant <- build_flow_profile(
  flow_data_subset = immigration_by_age_sex %>%
    filter(
      c_birth == "FOR",
      time %in% pooled_immigration_years_immigrant
    ),
  flow_col = "immigration",
  max_age = max_age
)

pooled_immigration_profile_non_immigrant <- build_flow_profile(
  flow_data_subset = immigration_by_age_sex %>%
    filter(
      c_birth == "NAT",
      time %in% pooled_immigration_years_non_immigrant
    ),
  flow_col = "immigration",
  max_age = max_age
)

pooled_emigration_profile_immigrant <- build_flow_profile(
  flow_data_subset = emigration_by_age_sex %>%
    filter(
      c_birth == "FOR",
      time %in% pooled_emigration_years_immigrant
    ),
  flow_col = "emigration",
  max_age = max_age
)

pooled_emigration_profile_non_immigrant <- build_flow_profile(
  flow_data_subset = emigration_by_age_sex %>%
    filter(
      c_birth == "NAT",
      time %in% pooled_emigration_years_non_immigrant
    ),
  flow_col = "emigration",
  max_age = max_age
)

pooled_migration_profiles <- list(
  immigrant = list(
    immigration = pooled_immigration_profile_immigrant,
    emigration = pooled_emigration_profile_immigrant
  ),
  non_immigrant = list(
    immigration = pooled_immigration_profile_non_immigrant,
    emigration = pooled_emigration_profile_non_immigrant
  )
)

# keep included countries and sort by country name
included_countries <- country_summary %>%
  filter(include_country) %>%
  arrange(country_name)

# compute common historical start year across all included countries
common_historical_start_year <- included_countries %>%
  summarize(
    common_historical_start_year = max(earliest_historical_year, na.rm = TRUE)
  ) %>%
  pull(common_historical_start_year)

excluded_countries <- country_summary %>%
  filter(!include_country) %>%
  arrange(country_name)

# ##############################################################################
# ############################### PROJECTIONS ##################################
# ##############################################################################

# run country projections in parallel
future::plan(
  future::multisession,
  workers = max(1, detected_cores - 1)
)

country_results <- future_map(
  .x = split(included_countries, seq_len(nrow(included_countries))),
  .f = function(country_row) {
    run_country_projection(
      country_row = country_row,
      historical_oasr = historical_oasr,
      population_data = population_age_sex,
      nativity_population_data = population_nativity_age_sex,
      fertility_data = fertility_age_specific,
      mortality_data = mortality_deaths,
      immigration_data = immigration_by_age_sex,
      emigration_data = emigration_by_age_sex,
      pooled_migration_profiles = pooled_migration_profiles,
      net_migration_rates = net_migration_rates,
      max_age = max_age,
      end_projection_year = end_projection_year,
      sex_ratio_at_birth = sex_ratio_at_birth
    )
  },
  .options = furrr_options(seed = TRUE)
)

future::plan(future::sequential)

# combine projection outputs across countries
projection_results_all <- country_results %>%
  map("projection") %>%
  bind_rows()

included_summary_final <- country_results %>%
  map("metadata") %>%
  bind_rows() %>%
  arrange(country_name)

# combine and align historical data for faceted plotting
historical_results_all <- map_dfr(
  country_results,
  function(country_result) {
    country_result$historical %>%
      mutate(
        geo = country_result$metadata$geo,
        country_name = country_result$metadata$country_name
      )
  }
) %>%
  filter(year >= common_historical_start_year)

# keep projected data from the common historical start year onward
projection_results_faceted <- projection_results_all %>%
  filter(year >= common_historical_start_year)

# compute old-age dependency ratio difference between average and zero migration
oadr_difference_by_country <- projection_results_all %>%
  filter(year == oadr_effect_year) %>%
  mutate(
    old_age_dependency_ratio = if_else(
      support_ratio > 0,
      100 / support_ratio,
      NA_real_
    )
  ) %>%
  group_by(geo, country_name) %>%
  summarize(
    oadr_avg_net_migration = first(
      old_age_dependency_ratio[scenario_type == "highlighted"],
      default = NA_real_
    ),
    oadr_zero_net_migration = first(
      old_age_dependency_ratio[abs(net_migration_rate) < 1e-12],
      default = NA_real_
    ),
    oadr_difference_pct = if_else(
      oadr_zero_net_migration > 0,
      100 * (oadr_avg_net_migration - oadr_zero_net_migration) / oadr_zero_net_migration,
      NA_real_
    ),
    .groups = "drop"
  ) %>%
  filter(
    !is.na(oadr_avg_net_migration),
    !is.na(oadr_zero_net_migration),
    !is.na(oadr_difference_pct)
  ) %>%
  arrange(desc(oadr_difference_pct))

# compute relative difference in oasr aging factor between average and zero migration
oasr_aging_effect_by_country <- projection_results_all %>%
  filter(year == oadr_effect_year) %>%
  group_by(geo, country_name) %>%
  summarize(
    oasr_avg_net_migration = first(
      support_ratio[scenario_type == "highlighted"],
      default = NA_real_
    ),
    oasr_zero_net_migration = first(
      support_ratio[abs(net_migration_rate) < 1e-12],
      default = NA_real_
    ),
    .groups = "drop"
  ) %>%
  left_join(
    historical_oasr %>%
      filter(year == oasr_reference_year) %>%
      transmute(
        geo,
        oasr_reference = oasr
      ),
    by = "geo"
  ) %>%
  mutate(
    aging_factor_avg_net_migration = if_else(
      oasr_avg_net_migration > 0,
      oasr_reference / oasr_avg_net_migration,
      NA_real_
    ),
    aging_factor_zero_net_migration = if_else(
      oasr_zero_net_migration > 0,
      oasr_reference / oasr_zero_net_migration,
      NA_real_
    ),
    aging_effect_pct = if_else(
      aging_factor_zero_net_migration > 0,
      100 * (aging_factor_avg_net_migration - aging_factor_zero_net_migration) / aging_factor_zero_net_migration,
      NA_real_
    )
  ) %>%
  filter(
    !is.na(oasr_reference),
    !is.na(oasr_avg_net_migration),
    !is.na(oasr_zero_net_migration),
    !is.na(aging_factor_avg_net_migration),
    !is.na(aging_factor_zero_net_migration),
    !is.na(aging_effect_pct)
  ) %>%
  arrange(desc(aging_effect_pct))

# build the country bar chart for old-age dependency ratio differences
oadr_difference_plot <- plot_oadr_difference_bar(
  oadr_difference_data = oadr_difference_by_country,
  projection_year = oadr_effect_year
)

# build the country bar chart for relative oasr aging effects
oasr_aging_effect_plot <- plot_oasr_aging_effect_bar(
  oasr_aging_effect_data = oasr_aging_effect_by_country,
  start_year = oasr_reference_year,
  end_year = oadr_effect_year
)

# build a faceted chart with common historical start year across countries
faceted_oasr_plot <- plot_faceted_oasr(
  historical_data = historical_results_all,
  projection_data = projection_results_faceted,
  metadata_data = included_summary_final,
  common_start_year = common_historical_start_year,
  end_projection_year = end_projection_year
)

# ##############################################################################
# ################################# CHARTS ####################################
# ##############################################################################

# save old-age dependency ratio difference chart
ggsave(
  filename = paste0(results_dir, "/oadr_difference_avg_vs_zero_", oadr_effect_year, ".png"),
  plot = oadr_difference_plot,
  width = 14,
  height = 10,
  dpi = 300,
  limitsize = FALSE
)

# save relative oasr aging-effect chart
ggsave(
  filename = paste0(
    results_dir,
    "/oasr_aging_effect_avg_vs_zero_",
    oasr_reference_year,
    "_",
    oadr_effect_year,
    ".png"
  ),
  plot = oasr_aging_effect_plot,
  width = 14,
  height = 10,
  dpi = 300,
  limitsize = FALSE
)

# save faceted oasr chart with common historical start year
ggsave(
  filename = paste0(
    results_dir,
    "/oasr_projection_faceted_common_start_",
    common_historical_start_year,
    ".png"
  ),
  plot = faceted_oasr_plot,
  width = 22,
  height = 16,
  dpi = 300,
  limitsize = FALSE
)

# create and save one chart per country
walk(
  country_results,
  function(country_result) {
    country_code <- country_result$metadata$geo
    country_name <- country_result$metadata$country_name
    projection_start_year <- country_result$metadata$projection_start_year
    highlighted_rate <- country_result$metadata$avg_actual_net_migration_rate

    country_plot <- plot_country_oasr(
      historical_data = country_result$historical,
      projection_data = country_result$projection,
      country_name = country_name,
      projection_start_year = projection_start_year,
      end_projection_year = end_projection_year,
      highlighted_rate = highlighted_rate
    )

    ggsave(
      filename = paste0(charts_dir, "/oasr_projection_", country_code, ".png"),
      plot = country_plot,
      width = 14,
      height = 8,
      dpi = 300,
      limitsize = FALSE
    )
  }
)

# ##############################################################################
# ################################# EXPORTS ###################################
# ##############################################################################

# export included-country summary for reporting
write_csv(
  included_summary_final,
  paste0(results_dir, "/included_country_summary.csv")
)

# export old-age dependency ratio differences for reporting
write_csv(
  oadr_difference_by_country,
  paste0(results_dir, "/oadr_difference_avg_vs_zero_", oadr_effect_year, ".csv")
)

# export relative oasr aging effects for reporting
write_csv(
  oasr_aging_effect_by_country,
  paste0(
    results_dir,
    "/oasr_aging_effect_avg_vs_zero_",
    oasr_reference_year,
    "_",
    oadr_effect_year,
    ".csv"
  )
)

# export data-availability details for migration-rate calculations
write_csv(
  country_summary %>%
    select(
      geo,
      country_name,
      latest_historical_year,
      available_year_count_immigrant,
      available_year_start_immigrant,
      available_year_end_immigrant,
      actual_rate_year_count_immigrant,
      actual_rate_year_start_immigrant,
      actual_rate_year_end_immigrant,
      available_year_count_non_immigrant,
      available_year_start_non_immigrant,
      available_year_end_non_immigrant,
      actual_rate_year_count_non_immigrant,
      actual_rate_year_start_non_immigrant,
      actual_rate_year_end_non_immigrant,
      avg_actual_net_migration_rate_immigrant,
      avg_actual_net_migration_rate_non_immigrant
    ) %>%
    arrange(country_name),
  paste0(results_dir, "/migration_rate_years_by_country.csv")
)

# export excluded-country summary for transparency
write_csv(
  excluded_countries %>%
    select(
      geo,
      country_name,
      earliest_historical_year,
      latest_historical_year,
      baseline_year,
      projection_start_year,
      has_population_at_baseline_year,
      nativity_population_year,
      nativity_population_source,
      fertility_year,
      mortality_year,
      migration_profile_year_immigrant,
      migration_profile_year_non_immigrant,
      emigration_profile_year_immigrant,
      emigration_profile_year_non_immigrant,
      migration_profile_source_immigrant,
      migration_profile_source_non_immigrant,
      emigration_profile_source_immigrant,
      emigration_profile_source_non_immigrant,
      available_year_count_immigrant,
      available_year_count_non_immigrant,
      actual_rate_year_count_immigrant,
      actual_rate_year_count_non_immigrant
    ),
  paste0(results_dir, "/excluded_country_summary.csv")
)

# export all projected values in long format
write_csv(
  projection_results_all,
  paste0(results_dir, "/oasr_projection_results_long.csv")
)
