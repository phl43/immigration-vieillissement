# load packages
library(dplyr)
library(furrr)
library(ggplot2)
library(haven)
library(purrr)
library(readr)
library(readxl)
library(tidyr)

# describe the model setup and scope
# note: the projection is for metropolitan france only
# note: immigrants are foreign-born and newborns are treated as native
# note: inflow and outflow profiles use IRAN and cohort balance from RP2019-2020
# note: employed ratios can be wage-adjusted using relative net monthly wage ratios

# set reproducibility options
set.seed(123)
detected_cores <- suppressWarnings(parallel::detectCores())

if (is.na(detected_cores) || detected_cores < 1) {
  detected_cores <- 1
}

options(mc.cores = detected_cores)

# #############################################################################
# ################################ PARAMETERS  ################################
# #############################################################################

# define projection horizon
start_year <- 2020
end_year <- 2050
max_age <- 100

# define fertility estimation parameters
fertility_age_min <- 15
fertility_age_max <- 50
fertility_age_groups <- c(
  "age_15_24",
  "age_25_29",
  "age_30_34",
  "age_35_39",
  "age_40_50"
)
fertility_group_widths <- tibble::tibble(
  age_group = fertility_age_groups,
  group_width = c(10, 5, 5, 5, 11)
)

# define sex ratio at birth
sex_ratio_at_birth <- 105 / 100

# define net migration rates for immigrants
# note: non-immigrant net migration rate defaults to the 2010-2021 average
net_migration_rates <- seq(0, 0.015, by = 0.001)

# define averaging window for migration rates
migration_rate_start_year <- 2010
migration_rate_end_year <- 2021

# define employment rate scenarios
# note: rates set to 1 replicate the old-age support ratio
employment_rates_oasr <- list(
  rate_native = 1,
  rate_immigrant = 1
)

# source: https://dares.travail-emploi.gouv.fr/publication/quelles-situations-sur-le-marche-du-travail-des-immigres-et-des-descendants-dimmigres
employment_rates_employed <- list(
  rate_native = 0.691,
  rate_immigrant = 0.612
)

# define wage ratio scenarios
# note: ratios set to 1 replicate the old-age support ratio
wage_ratios_oasr <- list(
  ratio_native = 1,
  ratio_immigrant = 1
)

# assume equal wages for natives and immigrants in employed-support runs
wage_ratios_employed <- list(
  ratio_native = 1,
  ratio_immigrant = 1
)

# define calibration values for 2020 using national-accounts labor income
# source: https://blog.observatoire-hexagone.org/p/le-vieillissement-de-la-population
# source: https://www.insee.fr/fr/statistiques/fichier/6438791/tee_2020.xlsx
# source: https://www.insee.fr/fr/statistiques/fichier/6438761/t_4102.xlsx
# source: https://www.insee.fr/fr/statistiques/fichier/6438763/t_7201.xlsx
# source: https://www.insee.fr/fr/statistiques/fichier/6438765/t_7301.xlsx
# source: https://www.insee.fr/fr/statistiques/fichier/6438767/t_7401.xlsx
# source: https://www.insee.fr/fr/statistiques/fichier/6438769/t_7501.xlsx
# source: https://drees.solidarites-sante.gouv.fr/sites/default/files/2022-05/Retr2022_Fiche10.xlsx
d1_2020_billion <- 1196.5946
b3n_2020_billion <- 113.310777
d291_2020_billion <- 28.8 + 5.22 + 9.05 + 0.565 + 1.03
labor_income_2020_billion <- d1_2020_billion + d291_2020_billion + b3n_2020_billion
pensions_2020_billion <- 331.64402
tau_calibration <- pensions_2020_billion / labor_income_2020_billion
calibration_year <- 2020


# define paths
mortality_path <- "data/external/morta_niv.xlsx"
migration_flows_path <- "data/external/IP2050.xlsx"
total_population_path <- "data/external/demo-pop-france.xlsx"
historical_population_path <- "data/external/fm_dod_struct_pop_4_fr.xls"

# define source urls for migration inputs
migration_flows_url <- "https://www.insee.fr/fr/statistiques/fichier/8570316/IP2050.xlsx"
total_population_url <- "https://www.insee.fr/fr/statistiques/fichier/5225246/demo-pop-france.xlsx"
historical_population_url <- "https://www.ined.fr/fichier/s_rubrique/156/fm_dod_struct_pop.4.fr.xls"

population_dir_2019 <- "data/RP/2019"
population_dir_2020 <- "data/RP/2020"
results_dir <- "results"

# #############################################################################
# ################################ FUNCTIONS  #################################
# #############################################################################

# expand grouped rates to single-year ages
build_asfr_vector <- function(group_rates, ages) {
  # initialize the age-specific vector
  asfr <- rep(0, length(ages))
  # assign grouped rates to ages
  asfr[ages >= 15 & ages <= 24] <- group_rates[1]
  asfr[ages >= 25 & ages <= 29] <- group_rates[2]
  asfr[ages >= 30 & ages <= 34] <- group_rates[3]
  asfr[ages >= 35 & ages <= 39] <- group_rates[4]
  asfr[ages >= 40 & ages <= 50] <- group_rates[5]
  asfr
}

# map single-year ages to fertility age groups
assign_fertility_age_group <- function(age) {
  case_when(
    age >= 15 & age <= 24 ~ "age_15_24",
    age >= 25 & age <= 29 ~ "age_25_29",
    age >= 30 & age <= 34 ~ "age_30_34",
    age >= 35 & age <= 39 ~ "age_35_39",
    age >= 40 & age <= 50 ~ "age_40_50",
    TRUE ~ NA_character_
  )
}

# read mortality table and return age-specific death probabilities
read_mortality <- function(sheet, max_age) {
  # read raw mortality table
  mortality_raw <- read_excel(
    mortality_path,
    sheet = sheet,
    skip = 8,
    col_names = FALSE,
    .name_repair = "unique_quiet"
  )

  # clean and convert to age-specific qx
  mortality_raw %>%
    transmute(
      age = suppressWarnings(readr::parse_number(as.character(...1))),
      qx = as.numeric(...2)
    ) %>%
    filter(!is.na(age), !is.na(qx)) %>%
    mutate(age = pmin(age, max_age)) %>%
    group_by(age) %>%
    summarize(qx = mean(qx), .groups = "drop") %>%
    arrange(age) %>%
    complete(age = 0:max_age, fill = list(qx = NA_real_)) %>%
    tidyr::fill(qx, .direction = "down") %>%
    mutate(qx = pmin(qx / 100000, 1))
}

# read census data and return population totals, inflow counts, and fertility inputs
read_population_profiles <- function(file_path, max_age) {
  # read microdata fields needed for age, sex, nativity, prior residence, and family links
  population_raw <- read_sav(
    file_path,
    col_select = c(REGION, NUMMR, NUMF, LPRF, AGEREV, SEXE, IMMI, METRODOM, IPONDI, IRAN)
  )

  # prepare individual-level records for metro france
  population_base <- population_raw %>%
    filter(METRODOM == "M") %>%
    transmute(
      region = as.character(REGION),
      nummr = as.character(NUMMR),
      numf = as.character(NUMF),
      lprf = as.character(LPRF),
      age = suppressWarnings(readr::parse_number(as.character(AGEREV))),
      sex = case_when(
        SEXE == "1" ~ "male",
        SEXE == "2" ~ "female",
        TRUE ~ NA_character_
      ),
      group = case_when(
        IMMI == "1" ~ "immigrant",
        IMMI == "2" ~ "native",
        TRUE ~ NA_character_
      ),
      iran = as.character(IRAN),
      weight = as.numeric(IPONDI)
    ) %>%
    filter(!is.na(age), !is.na(sex), !is.na(group), !is.na(weight)) %>%
    mutate(age = pmin(age, max_age))

  # summarize total population by age, sex, and group
  population_counts <- population_base %>%
    group_by(age, sex, group) %>%
    summarize(pop = sum(weight, na.rm = TRUE), .groups = "drop")

  # summarize inflows from abroad by age, sex, and group
  # note: IRAN codes 8 and 9 indicate residence abroad one year ago
  inflow_counts <- population_base %>%
    filter(iran %in% c("8", "9")) %>%
    group_by(age, sex, group) %>%
    summarize(pop = sum(weight, na.rm = TRUE), .groups = "drop")

  # define family ids and estimate births by mother's age and nativity
  family_base <- population_base %>%
    filter(
      numf %in% c("1", "2"),
      !is.na(region),
      !is.na(nummr)
    ) %>%
    mutate(family_id = paste(region, nummr, numf, sep = "_"))

  infants_by_family <- family_base %>%
    filter(age == 0) %>%
    group_by(family_id) %>%
    summarize(infant_weight = sum(weight, na.rm = TRUE), .groups = "drop") %>%
    filter(infant_weight > 0)

  candidate_mothers <- family_base %>%
    filter(
      sex == "female",
      age >= fertility_age_min,
      age <= fertility_age_max
    ) %>%
    mutate(is_primary_mother = lprf %in% c("1", "2")) %>%
    group_by(family_id, age, group, is_primary_mother) %>%
    summarize(candidate_weight = sum(weight, na.rm = TRUE), .groups = "drop")

  family_candidate_weights <- candidate_mothers %>%
    group_by(family_id) %>%
    summarize(
      primary_weight = sum(
        if_else(is_primary_mother, candidate_weight, 0),
        na.rm = TRUE
      ),
      total_weight = sum(candidate_weight, na.rm = TRUE),
      .groups = "drop"
    )

  selected_mothers <- candidate_mothers %>%
    inner_join(family_candidate_weights, by = "family_id") %>%
    filter(
      if_else(
        primary_weight > 0,
        is_primary_mother,
        total_weight > 0
      )
    ) %>%
    group_by(family_id) %>%
    mutate(candidate_total_weight = sum(candidate_weight, na.rm = TRUE)) %>%
    ungroup() %>%
    filter(candidate_total_weight > 0)

  births_by_mother_age <- infants_by_family %>%
    inner_join(selected_mothers, by = "family_id") %>%
    mutate(
      estimated_births = infant_weight * candidate_weight / candidate_total_weight
    ) %>%
    group_by(age, group) %>%
    summarize(estimated_births = sum(estimated_births, na.rm = TRUE), .groups = "drop")

  matched_family_ids <- selected_mothers %>%
    distinct(family_id)

  fertility_diagnostics <- infants_by_family %>%
    mutate(has_match = family_id %in% matched_family_ids$family_id) %>%
    summarize(
      infant_weight_total = sum(infant_weight, na.rm = TRUE),
      infant_weight_matched = sum(
        if_else(has_match, infant_weight, 0),
        na.rm = TRUE
      ),
      .groups = "drop"
    )

  list(
    population = population_counts,
    inflows = inflow_counts,
    births_by_mother_age = births_by_mother_age,
    fertility_diagnostics = fertility_diagnostics
  )
}

# age a population vector by one year using mortality
age_one_year <- function(pop, mort) {
  # shift survivors to the next age
  max_age <- length(pop) - 1
  new_pop <- numeric(length(pop))
  new_pop[2:(max_age + 1)] <- pop[1:max_age] * (1 - mort[1:max_age])

  # keep survivors in the open-ended age group
  new_pop[max_age + 1] <- new_pop[max_age + 1] + pop[max_age + 1] * (1 - mort[max_age + 1])
  new_pop
}

# build an age vector for a group and sex
build_population_vector <- function(population_df, group_name, sex_name, ages) {
  # return a vector ordered by single-year age
  population_df %>%
    filter(group == group_name, sex == sex_name) %>%
    complete(age = ages, fill = list(pop = 0)) %>%
    arrange(age) %>%
    pull(pop)
}

# build a flow profile for a group and sex
build_flow_profile <- function(flow_df, group_name, sex_name, ages) {
  # return a vector ordered by single-year age
  flow_df %>%
    filter(group == group_name, sex == sex_name) %>%
    complete(age = ages, fill = list(pop = 0)) %>%
    arrange(age) %>%
    pull(pop)
}

# compute inflow and outflow totals from net and gross rates
compute_flow_totals <- function(net_rate, gross_rate, total_pop) {
  # compute implied inflow and outflow totals
  inflow_total <- (gross_rate + net_rate) * total_pop / 2
  outflow_total <- (gross_rate - net_rate) * total_pop / 2

  # ensure totals are non-negative
  if (inflow_total < 0) {
    inflow_total <- 0
    outflow_total <- -net_rate * total_pop
  }

  if (outflow_total < 0) {
    outflow_total <- 0
    inflow_total <- net_rate * total_pop
  }

  list(
    inflow_total = inflow_total,
    outflow_total = outflow_total
  )
}

# parse numeric values that might be stored as numeric or character
parse_number_safe <- function(x) {
  # return numeric values after parsing
  suppressWarnings(as.numeric(readr::parse_number(as.character(x))))
}

# compute the employed support ratio from population vectors and wage ratios
compute_employed_support_ratio <- function(
  pop_native_m,
  pop_native_f,
  pop_imm_m,
  pop_imm_f,
  rate_native,
  rate_immigrant,
  ratio_native,
  ratio_immigrant
) {
  # define age grid for aggregation
  ages <- 0:(length(pop_native_m) - 1)
  total_pop_by_age <- pop_native_m + pop_native_f + pop_imm_m + pop_imm_f
  total_native_by_age <- pop_native_m + pop_native_f
  total_immigrant_by_age <- pop_imm_m + pop_imm_f

  # compute population totals for working ages and seniors
  native_15_64 <- sum(total_native_by_age[ages >= 15 & ages <= 64])
  immigrant_15_64 <- sum(total_immigrant_by_age[ages >= 15 & ages <= 64])
  total_65_plus <- sum(total_pop_by_age[ages >= 65])

  # apply wage ratios to compute equivalent employed workers
  employed_native_equiv <- native_15_64 * rate_native * ratio_native
  employed_immigrant_equiv <- immigrant_15_64 * rate_immigrant * ratio_immigrant

  # return employed support ratio
  (employed_native_equiv + employed_immigrant_equiv) / total_65_plus
}

# run the projection and return a time series of the employed support ratio
project_support_ratio_time_series <- function(
  net_migration_rate_immigrant,
  net_migration_rate_non_immigrant = avg_net_migration_rate_non_immigrant,
  pop_native_m,
  pop_native_f,
  pop_imm_m,
  pop_imm_f,
  asfr_native,
  asfr_imm,
  mort_m,
  mort_f,
  inflow_profile_imm_m,
  inflow_profile_imm_f,
  outflow_profile_imm_m,
  outflow_profile_imm_f,
  inflow_profile_non_m,
  inflow_profile_non_f,
  outflow_profile_non_m,
  outflow_profile_non_f,
  gross_rate_immigrant,
  gross_rate_non_immigrant,
  rate_native,
  rate_immigrant,
  ratio_native,
  ratio_immigrant,
  start_year,
  end_year,
  sex_ratio_at_birth
) {
  # compute male share at birth
  male_share <- sex_ratio_at_birth / (1 + sex_ratio_at_birth)

  # compute global net migration rate from immigrant and non-immigrant rates
  global_net_migration_rate <- convert_immigrant_to_global_net_migration_rate(
    immigrant_rate = net_migration_rate_immigrant,
    non_immigrant_rate = net_migration_rate_non_immigrant
  )

  # initialize time series storage
  years <- start_year:end_year
  support_values <- numeric(length(years))
  support_values[1] <- compute_employed_support_ratio(
    pop_native_m = pop_native_m,
    pop_native_f = pop_native_f,
    pop_imm_m = pop_imm_m,
    pop_imm_f = pop_imm_f,
    rate_native = rate_native,
    rate_immigrant = rate_immigrant,
    ratio_native = ratio_native,
    ratio_immigrant = ratio_immigrant
  )

  # run yearly projection loop
  for (index in seq_len(length(years) - 1)) {
    year <- years[index]
    # compute total population and flow totals
    total_pop <- sum(pop_native_m) + sum(pop_native_f) + sum(pop_imm_m) + sum(pop_imm_f)
    flow_totals_immigrant <- compute_flow_totals(
      net_rate = net_migration_rate_immigrant,
      gross_rate = gross_rate_immigrant,
      total_pop = total_pop
    )
    flow_totals_non_immigrant <- compute_flow_totals(
      net_rate = net_migration_rate_non_immigrant,
      gross_rate = gross_rate_non_immigrant,
      total_pop = total_pop
    )

    # compute births by group
    births_native <- sum(pop_native_f * asfr_native)
    births_imm <- sum(pop_imm_f * asfr_imm)
    total_births <- births_native + births_imm

    # age the population forward with mortality
    pop_native_m <- age_one_year(pop_native_m, mort_m)
    pop_native_f <- age_one_year(pop_native_f, mort_f)
    pop_imm_m <- age_one_year(pop_imm_m, mort_m)
    pop_imm_f <- age_one_year(pop_imm_f, mort_f)

    # add newborns to the native population
    pop_native_m[1] <- pop_native_m[1] + total_births * male_share
    pop_native_f[1] <- pop_native_f[1] + total_births * (1 - male_share)

    # apply inflows using age and sex profiles
    pop_imm_m <- pop_imm_m + flow_totals_immigrant$inflow_total * inflow_profile_imm_m
    pop_imm_f <- pop_imm_f + flow_totals_immigrant$inflow_total * inflow_profile_imm_f
    pop_native_m <- pop_native_m + flow_totals_non_immigrant$inflow_total * inflow_profile_non_m
    pop_native_f <- pop_native_f + flow_totals_non_immigrant$inflow_total * inflow_profile_non_f

    # apply outflows using age and sex profiles
    pop_imm_m <- pmax(pop_imm_m - flow_totals_immigrant$outflow_total * outflow_profile_imm_m, 0)
    pop_imm_f <- pmax(pop_imm_f - flow_totals_immigrant$outflow_total * outflow_profile_imm_f, 0)
    pop_native_m <- pmax(pop_native_m - flow_totals_non_immigrant$outflow_total * outflow_profile_non_m, 0)
    pop_native_f <- pmax(pop_native_f - flow_totals_non_immigrant$outflow_total * outflow_profile_non_f, 0)

    # store the employed support ratio for the next year
    support_values[index + 1] <- compute_employed_support_ratio(
      pop_native_m = pop_native_m,
      pop_native_f = pop_native_f,
      pop_imm_m = pop_imm_m,
      pop_imm_f = pop_imm_f,
      rate_native = rate_native,
      rate_immigrant = rate_immigrant,
      ratio_native = ratio_native,
      ratio_immigrant = ratio_immigrant
    )
  }

  tibble(
    net_migration_rate_immigrant = net_migration_rate_immigrant,
    net_migration_rate_non_immigrant = net_migration_rate_non_immigrant,
    net_migration_rate_global = global_net_migration_rate,
    year = years,
    support_ratio = support_values
  )
}

# build a time-series plot with right-edge labels for migration scenarios
plot_rate_time_series <- function(
  data,
  value_col,
  plot_title,
  y_label,
  start_year,
  end_year,
  rate_col = "net_migration_rate_immigrant",
  highlighted_rate = NULL
) {
  # tag the highlighted migration scenario if requested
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

  # prepare end-year labels
  label_data <- plot_data %>%
    filter(year == end_year) %>%
    mutate(label = scales::percent(.data[[rate_col]], accuracy = 0.01))

  # build plot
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
    xlab("Year") +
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
    ) +
    labs(
      caption = "Source: INSEE (RP2019-2020, morta_niv, IP2050, demo-pop-france, fm_dod_struct_pop.4) - Chart by Philippe Lemoine (@phl43)"
    )
}

# convert immigrant net migration rates to global rates
convert_immigrant_to_global_net_migration_rate <- function(
  immigrant_rate,
  non_immigrant_rate = avg_net_migration_rate_non_immigrant
) {
  # return total net migration rate as the sum of immigrant and non-immigrant rates
  immigrant_rate + non_immigrant_rate
}


# #############################################################################
# ############################# DATA PREPARATION  #############################
# #############################################################################

# define age grid
ages <- 0:max_age

# source: https://www.insee.fr/fr/statistiques/fichier/8570316/IP2050.xlsx
# source: https://www.insee.fr/fr/statistiques/fichier/5225246/demo-pop-france.xlsx
# create external data folder if needed
dir.create(
  "data/external",
  showWarnings = FALSE,
  recursive = TRUE
)

# download migration and population files if needed
if (!file.exists(migration_flows_path)) {
  download.file(
    migration_flows_url,
    migration_flows_path,
    mode = "wb"
  )
}

if (!file.exists(total_population_path)) {
  download.file(
    total_population_url,
    total_population_path,
    mode = "wb"
  )
}

if (!file.exists(historical_population_path)) {
  download.file(
    historical_population_url,
    historical_population_path,
    mode = "wb"
  )
}

# read migration flows for immigrants
migration_flows_immigrant <- read_excel(
  migration_flows_path,
  sheet = "Figure 2a",
  skip = 2
) %>%
  transmute(
    year = parse_number_safe(Année),
    inflow_immigrant = parse_number_safe(`Entrées (1)`),
    outflow_immigrant = parse_number_safe(`Sorties (2)`),
    net_migration_immigrant = parse_number_safe(`Solde migratoire = (1) - (2)`)
  ) %>%
  filter(!is.na(year)) %>%
  group_by(year) %>%
  summarize(
    inflow_immigrant = sum(inflow_immigrant, na.rm = TRUE),
    outflow_immigrant = sum(outflow_immigrant, na.rm = TRUE),
    net_migration_immigrant = sum(net_migration_immigrant, na.rm = TRUE),
    .groups = "drop"
  )

# read migration flows for non-immigrants
migration_flows_non_immigrant <- read_excel(
  migration_flows_path,
  sheet = "Figure 2b",
  skip = 2
) %>%
  transmute(
    year = parse_number_safe(Année),
    inflow_non_immigrant = parse_number_safe(`Entrées (1)`),
    outflow_non_immigrant = parse_number_safe(`Sorties (2)`),
    net_migration_non_immigrant = parse_number_safe(`Solde migratoire = (1) - (2)`)
  ) %>%
  filter(!is.na(year)) %>%
  group_by(year) %>%
  summarize(
    inflow_non_immigrant = sum(inflow_non_immigrant, na.rm = TRUE),
    outflow_non_immigrant = sum(outflow_non_immigrant, na.rm = TRUE),
    net_migration_non_immigrant = sum(net_migration_non_immigrant, na.rm = TRUE),
    .groups = "drop"
  )

# read total population for metropolitan france
population_total <- read_excel(
  total_population_path,
  sheet = "Données",
  skip = 3
) %>%
  transmute(
    year = parse_number_safe(Année),
    population_total = parse_number_safe(`France métropolitaine`)
  ) %>%
  filter(!is.na(year), !is.na(population_total)) %>%
  group_by(year) %>%
  summarize(population_total = mean(population_total, na.rm = TRUE), .groups = "drop")

# compute average net migration rates between 2010 and 2021
migration_rate_series <- population_total %>%
  inner_join(migration_flows_immigrant, by = "year") %>%
  inner_join(migration_flows_non_immigrant, by = "year") %>%
  filter(year >= migration_rate_start_year, year <= migration_rate_end_year) %>%
  mutate(
    net_migration_rate_immigrant = net_migration_immigrant / population_total,
    net_migration_rate_non_immigrant = net_migration_non_immigrant / population_total,
    net_migration_rate_global = net_migration_rate_immigrant + net_migration_rate_non_immigrant
  )

# compute averages for default assumptions
avg_net_migration_rate_immigrant <- mean(
  migration_rate_series$net_migration_rate_immigrant,
  na.rm = TRUE
)
avg_net_migration_rate_non_immigrant <- mean(
  migration_rate_series$net_migration_rate_non_immigrant,
  na.rm = TRUE
)
avg_net_migration_rate_global <- avg_net_migration_rate_immigrant + avg_net_migration_rate_non_immigrant

# replace the nearest immigrant migration scenario by the historical average rate
closest_rate_index <- which.min(abs(net_migration_rates - avg_net_migration_rate_immigrant))
net_migration_rates[closest_rate_index] <- avg_net_migration_rate_immigrant
net_migration_rates <- sort(net_migration_rates)

# compute global net migration rates implied by immigrant scenarios
migration_rate_scenarios <- tibble(
  net_migration_rate_immigrant = net_migration_rates,
  net_migration_rate_non_immigrant = avg_net_migration_rate_non_immigrant,
  net_migration_rate_global = convert_immigrant_to_global_net_migration_rate(net_migration_rates)
)

# store average rates for reporting
migration_rate_summary <- tibble(
  avg_net_migration_rate_immigrant = avg_net_migration_rate_immigrant,
  avg_net_migration_rate_non_immigrant = avg_net_migration_rate_non_immigrant,
  avg_net_migration_rate_global = avg_net_migration_rate_global
)

# source: https://www.ined.fr/fichier/s_rubrique/156/fm_dod_struct_pop.4.fr.xls
# note: this series is sourced from INSEE and reported by ined
# build historical old-age support ratio before the projection start
historical_oasr <- read_excel(
  historical_population_path,
  sheet = "Structure population",
  col_names = FALSE,
  .name_repair = "unique_quiet"
) %>%
  transmute(
    year = parse_number_safe(...1),
    pop_0_19 = parse_number_safe(...3),
    pop_0_14 = parse_number_safe(...4),
    pop_20_59 = parse_number_safe(...5),
    pop_60_64 = parse_number_safe(...6),
    pop_65_plus = parse_number_safe(...7)
  ) %>%
  filter(!is.na(year), year < start_year, !is.na(pop_65_plus), pop_65_plus > 0) %>%
  mutate(
    support_ratio = ((pop_0_19 - pop_0_14) + pop_20_59 + pop_60_64) / pop_65_plus
  ) %>%
  select(year, support_ratio) %>%
  arrange(year)

# extract 2019 inflow and outflow totals
migration_totals_2019 <- population_total %>%
  filter(year == 2019) %>%
  select(population_total) %>%
  mutate(year = 2019) %>%
  inner_join(
    migration_flows_immigrant %>% filter(year == 2019),
    by = "year"
  ) %>%
  inner_join(
    migration_flows_non_immigrant %>% filter(year == 2019),
    by = "year"
  )

# compute gross migration rates for 2019
gross_rate_immigrant <- (migration_totals_2019$inflow_immigrant +
  migration_totals_2019$outflow_immigrant) / migration_totals_2019$population_total
gross_rate_non_immigrant <- (migration_totals_2019$inflow_non_immigrant +
  migration_totals_2019$outflow_non_immigrant) / migration_totals_2019$population_total

# store total inflows and outflows in persons
inflow_total_immigrant_2019 <- migration_totals_2019$inflow_immigrant * 1000
outflow_total_immigrant_2019 <- migration_totals_2019$outflow_immigrant * 1000
inflow_total_non_immigrant_2019 <- migration_totals_2019$inflow_non_immigrant * 1000
outflow_total_non_immigrant_2019 <- migration_totals_2019$outflow_non_immigrant * 1000

# source: https://www.insee.fr/fr/statistiques/fichier/8670202/morta_niv.xlsx
# read mortality rates by sex
mortality_f <- read_mortality("F - 2020_2024", max_age)
mortality_m <- read_mortality("H - 2020_2024", max_age)

# extract mortality vectors
mort_f <- mortality_f %>%
  arrange(age) %>%
  pull(qx)

mort_m <- mortality_m %>%
  arrange(age) %>%
  pull(qx)

# source: RP2019 and RP2020 microdata in data/RP
# list census files for 2019 and 2020
population_files_2019 <- list.files(
  population_dir_2019,
  pattern = "^rp19indreg.*\\.sav$",
  full.names = TRUE
) %>%
  sort()

population_files_2020 <- list.files(
  population_dir_2020,
  pattern = "^rp20indreg.*\\.sav$",
  full.names = TRUE
) %>%
  sort()

# read population counts and inflow counts
population_summaries_2019 <- population_files_2019 %>%
  map(
    read_population_profiles,
    max_age = max_age
  )

population_summaries_2020 <- population_files_2020 %>%
  map(
    read_population_profiles,
    max_age = max_age
  )

# combine population totals for 2019
population_2019 <- population_summaries_2019 %>%
  map_dfr("population") %>%
  group_by(age, sex, group) %>%
  summarize(pop = sum(pop), .groups = "drop") %>%
  complete(
    age = 0:max_age,
    sex = c("male", "female"),
    group = c("native", "immigrant"),
    fill = list(pop = 0)
  ) %>%
  arrange(group, sex, age)

# combine population totals for 2020
population_2020 <- population_summaries_2020 %>%
  map_dfr("population") %>%
  group_by(age, sex, group) %>%
  summarize(pop = sum(pop), .groups = "drop") %>%
  complete(
    age = 0:max_age,
    sex = c("male", "female"),
    group = c("native", "immigrant"),
    fill = list(pop = 0)
  ) %>%
  arrange(group, sex, age)

# combine inflow totals from 2020 using IRAN
inflows_2020 <- population_summaries_2020 %>%
  map_dfr("inflows") %>%
  group_by(age, sex, group) %>%
  summarize(pop = sum(pop), .groups = "drop") %>%
  complete(
    age = 0:max_age,
    sex = c("male", "female"),
    group = c("native", "immigrant"),
    fill = list(pop = 0)
  ) %>%
  arrange(group, sex, age)

# estimate fertility by mother's age and nativity from rp2020 family links
fertility_births_2020 <- population_summaries_2020 %>%
  map_dfr("births_by_mother_age") %>%
  group_by(age, group) %>%
  summarize(estimated_births = sum(estimated_births, na.rm = TRUE), .groups = "drop")

# compute matching diagnostics for infant-to-mother assignment
fertility_diagnostics_2020 <- population_summaries_2020 %>%
  map_dfr("fertility_diagnostics") %>%
  summarize(
    infant_weight_total = sum(infant_weight_total, na.rm = TRUE),
    infant_weight_matched = sum(infant_weight_matched, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    infant_match_share = if_else(
      infant_weight_total > 0,
      infant_weight_matched / infant_weight_total,
      NA_real_
    )
  )

if (
  nrow(fertility_births_2020) == 0 ||
    fertility_diagnostics_2020$infant_weight_matched <= 0
) {
  stop("fertility estimation failed because no births could be matched to mothers")
}

# build female exposure by age and nativity from rp2020
fertility_exposure_2020 <- population_2020 %>%
  filter(
    sex == "female",
    age >= fertility_age_min,
    age <= 50
  ) %>%
  mutate(age_group = assign_fertility_age_group(age)) %>%
  filter(!is.na(age_group)) %>%
  group_by(group, age_group) %>%
  summarize(female_population = sum(pop, na.rm = TRUE), .groups = "drop")

# aggregate estimated births to fertility age groups
fertility_births_group_2020 <- fertility_births_2020 %>%
  mutate(age_group = assign_fertility_age_group(age)) %>%
  filter(!is.na(age_group)) %>%
  group_by(group, age_group) %>%
  summarize(estimated_births = sum(estimated_births, na.rm = TRUE), .groups = "drop")

# compute age-specific fertility rates by nativity
fertility_asfr_group_2020 <- fertility_births_group_2020 %>%
  full_join(fertility_exposure_2020, by = c("group", "age_group")) %>%
  mutate(
    estimated_births = replace_na(estimated_births, 0),
    female_population = replace_na(female_population, 0),
    asfr_group = if_else(
      female_population > 0,
      estimated_births / female_population,
      0
    )
  ) %>%
  complete(
    group = c("native", "immigrant"),
    age_group = fertility_age_groups,
    fill = list(
      estimated_births = 0,
      female_population = 0,
      asfr_group = 0
    )
  ) %>%
  mutate(age_group = factor(age_group, levels = fertility_age_groups)) %>%
  arrange(group, age_group) %>%
  mutate(age_group = as.character(age_group))

# extract grouped asfr vectors by nativity
asfr_native_group <- fertility_asfr_group_2020 %>%
  filter(group == "native") %>%
  arrange(factor(age_group, levels = fertility_age_groups)) %>%
  pull(asfr_group)

asfr_immigrant_group <- fertility_asfr_group_2020 %>%
  filter(group == "immigrant") %>%
  arrange(factor(age_group, levels = fertility_age_groups)) %>%
  pull(asfr_group)

# expand grouped rates to single-year ages
asfr_native <- build_asfr_vector(asfr_native_group, ages)
asfr_immigrant <- build_asfr_vector(asfr_immigrant_group, ages)

# summarize implied tfrs from estimated asfrs
fertility_tfr_summary <- fertility_asfr_group_2020 %>%
  left_join(fertility_group_widths, by = "age_group") %>%
  group_by(group) %>%
  summarize(
    implied_tfr = sum(asfr_group * group_width, na.rm = TRUE),
    .groups = "drop"
  )

# build baseline populations for 2019 and 2020
pop_2019_native_m <- build_population_vector(population_2019, "native", "male", ages)
pop_2019_native_f <- build_population_vector(population_2019, "native", "female", ages)
pop_2019_imm_m <- build_population_vector(population_2019, "immigrant", "male", ages)
pop_2019_imm_f <- build_population_vector(population_2019, "immigrant", "female", ages)

pop_2020_native_m <- build_population_vector(population_2020, "native", "male", ages)
pop_2020_native_f <- build_population_vector(population_2020, "native", "female", ages)
pop_2020_imm_m <- build_population_vector(population_2020, "immigrant", "male", ages)
pop_2020_imm_f <- build_population_vector(population_2020, "immigrant", "female", ages)

# compute inflow profiles from IRAN for 2019 inflows
inflow_total_immigrant <- sum(inflows_2020$pop[inflows_2020$group == "immigrant"], na.rm = TRUE)
inflow_total_non_immigrant <- sum(inflows_2020$pop[inflows_2020$group == "native"], na.rm = TRUE)

if (inflow_total_immigrant <= 0 || inflow_total_non_immigrant <= 0) {
  stop("inflow totals from IRAN are zero; cannot build inflow profiles")
}

inflow_profile_imm_m <- build_flow_profile(inflows_2020, "immigrant", "male", ages) / inflow_total_immigrant
inflow_profile_imm_f <- build_flow_profile(inflows_2020, "immigrant", "female", ages) / inflow_total_immigrant
inflow_profile_non_m <- build_flow_profile(inflows_2020, "native", "male", ages) / inflow_total_non_immigrant
inflow_profile_non_f <- build_flow_profile(inflows_2020, "native", "female", ages) / inflow_total_non_immigrant

# scale inflow counts to INSEE totals for 2019
inflow_scale_immigrant <- inflow_total_immigrant_2019 / inflow_total_immigrant
inflow_scale_non_immigrant <- inflow_total_non_immigrant_2019 / inflow_total_non_immigrant

inflow_imm_m_scaled <- build_flow_profile(inflows_2020, "immigrant", "male", ages) * inflow_scale_immigrant
inflow_imm_f_scaled <- build_flow_profile(inflows_2020, "immigrant", "female", ages) * inflow_scale_immigrant
inflow_non_m_scaled <- build_flow_profile(inflows_2020, "native", "male", ages) * inflow_scale_non_immigrant
inflow_non_f_scaled <- build_flow_profile(inflows_2020, "native", "female", ages) * inflow_scale_non_immigrant

# compute expected 2020 populations absent migration
expected_2020_imm_m <- age_one_year(pop_2019_imm_m, mort_m)
expected_2020_imm_f <- age_one_year(pop_2019_imm_f, mort_f)
expected_2020_native_m <- age_one_year(pop_2019_native_m, mort_m)
expected_2020_native_f <- age_one_year(pop_2019_native_f, mort_f)

# compute births in 2019 and add to non-immigrants
births_native_2019 <- sum(pop_2019_native_f * asfr_native)
births_immigrant_2019 <- sum(pop_2019_imm_f * asfr_immigrant)
total_births_2019 <- births_native_2019 + births_immigrant_2019
male_share <- sex_ratio_at_birth / (1 + sex_ratio_at_birth)
expected_2020_native_m[1] <- expected_2020_native_m[1] + total_births_2019 * male_share
expected_2020_native_f[1] <- expected_2020_native_f[1] + total_births_2019 * (1 - male_share)

# compute net migration by age and sex from cohort balance
net_migration_imm_m <- pop_2020_imm_m - expected_2020_imm_m
net_migration_imm_f <- pop_2020_imm_f - expected_2020_imm_f
net_migration_non_m <- pop_2020_native_m - expected_2020_native_m
net_migration_non_f <- pop_2020_native_f - expected_2020_native_f

# compute outflow counts as residuals and scale to INSEE totals
outflow_imm_m_raw <- pmax(inflow_imm_m_scaled - net_migration_imm_m, 0)
outflow_imm_f_raw <- pmax(inflow_imm_f_scaled - net_migration_imm_f, 0)
outflow_non_m_raw <- pmax(inflow_non_m_scaled - net_migration_non_m, 0)
outflow_non_f_raw <- pmax(inflow_non_f_scaled - net_migration_non_f, 0)

outflow_total_immigrant_raw <- sum(outflow_imm_m_raw + outflow_imm_f_raw, na.rm = TRUE)
outflow_total_non_immigrant_raw <- sum(outflow_non_m_raw + outflow_non_f_raw, na.rm = TRUE)

if (outflow_total_immigrant_raw <= 0 || outflow_total_non_immigrant_raw <= 0) {
  stop("outflow totals from cohort balance are zero; cannot build outflow profiles")
}

outflow_scale_immigrant <- outflow_total_immigrant_2019 / outflow_total_immigrant_raw
outflow_scale_non_immigrant <- outflow_total_non_immigrant_2019 / outflow_total_non_immigrant_raw

outflow_imm_m <- outflow_imm_m_raw * outflow_scale_immigrant
outflow_imm_f <- outflow_imm_f_raw * outflow_scale_immigrant
outflow_non_m <- outflow_non_m_raw * outflow_scale_non_immigrant
outflow_non_f <- outflow_non_f_raw * outflow_scale_non_immigrant

# compute outflow profiles by age and sex
outflow_profile_imm_m <- outflow_imm_m / outflow_total_immigrant_2019
outflow_profile_imm_f <- outflow_imm_f / outflow_total_immigrant_2019
outflow_profile_non_m <- outflow_non_m / outflow_total_non_immigrant_2019
outflow_profile_non_f <- outflow_non_f / outflow_total_non_immigrant_2019

# split baseline populations for projections
pop_native_m <- pop_2020_native_m
pop_native_f <- pop_2020_native_f
pop_imm_m <- pop_2020_imm_m
pop_imm_f <- pop_2020_imm_f

# #############################################################################
# ################################ PROJECTION  ################################
# #############################################################################

# set seed and plan parallel execution
set.seed(123)
future::plan(
  future::multisession,
  workers = max(1, detected_cores - 1)
)

# run projections for the baseline support ratio scenario
projection_results_oasr <- future_map_dfr(
  net_migration_rates,
  ~ project_support_ratio_time_series(
    net_migration_rate_immigrant = .x,
    pop_native_m = pop_native_m,
    pop_native_f = pop_native_f,
    pop_imm_m = pop_imm_m,
    pop_imm_f = pop_imm_f,
    asfr_native = asfr_native,
    asfr_imm = asfr_immigrant,
    mort_m = mort_m,
    mort_f = mort_f,
    inflow_profile_imm_m = inflow_profile_imm_m,
    inflow_profile_imm_f = inflow_profile_imm_f,
    outflow_profile_imm_m = outflow_profile_imm_m,
    outflow_profile_imm_f = outflow_profile_imm_f,
    inflow_profile_non_m = inflow_profile_non_m,
    inflow_profile_non_f = inflow_profile_non_f,
    outflow_profile_non_m = outflow_profile_non_m,
    outflow_profile_non_f = outflow_profile_non_f,
    gross_rate_immigrant = gross_rate_immigrant,
    gross_rate_non_immigrant = gross_rate_non_immigrant,
    rate_native = employment_rates_oasr$rate_native,
    rate_immigrant = employment_rates_oasr$rate_immigrant,
    ratio_native = wage_ratios_oasr$ratio_native,
    ratio_immigrant = wage_ratios_oasr$ratio_immigrant,
    net_migration_rate_non_immigrant = avg_net_migration_rate_non_immigrant,
    start_year = start_year,
    end_year = end_year,
    sex_ratio_at_birth = sex_ratio_at_birth
  ),
  .options = furrr::furrr_options(seed = TRUE)
)

# run projections for the employed support ratio scenario
projection_results_employed <- future_map_dfr(
  net_migration_rates,
  ~ project_support_ratio_time_series(
    net_migration_rate_immigrant = .x,
    pop_native_m = pop_native_m,
    pop_native_f = pop_native_f,
    pop_imm_m = pop_imm_m,
    pop_imm_f = pop_imm_f,
    asfr_native = asfr_native,
    asfr_imm = asfr_immigrant,
    mort_m = mort_m,
    mort_f = mort_f,
    inflow_profile_imm_m = inflow_profile_imm_m,
    inflow_profile_imm_f = inflow_profile_imm_f,
    outflow_profile_imm_m = outflow_profile_imm_m,
    outflow_profile_imm_f = outflow_profile_imm_f,
    inflow_profile_non_m = inflow_profile_non_m,
    inflow_profile_non_f = inflow_profile_non_f,
    outflow_profile_non_m = outflow_profile_non_m,
    outflow_profile_non_f = outflow_profile_non_f,
    gross_rate_immigrant = gross_rate_immigrant,
    gross_rate_non_immigrant = gross_rate_non_immigrant,
    rate_native = employment_rates_employed$rate_native,
    rate_immigrant = employment_rates_employed$rate_immigrant,
    ratio_native = wage_ratios_employed$ratio_native,
    ratio_immigrant = wage_ratios_employed$ratio_immigrant,
    net_migration_rate_non_immigrant = avg_net_migration_rate_non_immigrant,
    start_year = start_year,
    end_year = end_year,
    sex_ratio_at_birth = sex_ratio_at_birth
  ),
  .options = furrr::furrr_options(seed = TRUE)
)


# #############################################################################
# ################################# RESULTS  ##################################
# #############################################################################

# compute replacement rate series with fixed contribution rate
replacement_rate_series <- projection_results_employed %>%
  mutate(replacement_rate = support_ratio / (1 / tau_calibration - 1))

# compute replacement rate at calibration year for each migration scenario
replacement_rate_calibration_by_migration <- replacement_rate_series %>%
  filter(year == calibration_year) %>%
  transmute(
    net_migration_rate_immigrant,
    replacement_rate_calibration = replacement_rate
  ) %>%
  ungroup()

# compute contribution rate series with fixed replacement rate
contribution_rate_series <- projection_results_employed %>%
  left_join(
    replacement_rate_calibration_by_migration,
    by = "net_migration_rate_immigrant"
  ) %>%
  mutate(
    contribution_rate = 1 / ((support_ratio / replacement_rate_calibration) + 1)
  ) %>%
  select(-replacement_rate_calibration)

# create output folder
# note: use results instead of figures for this project layout
dir.create(
  results_dir,
  showWarnings = FALSE
)

# build a combined historical and projected old-age support ratio series
historical_oasr_expanded <- crossing(
  net_migration_rate_immigrant = net_migration_rates,
  historical_oasr
) %>%
  mutate(
    net_migration_rate_non_immigrant = avg_net_migration_rate_non_immigrant,
    net_migration_rate_global = convert_immigrant_to_global_net_migration_rate(net_migration_rate_immigrant)
  ) %>%
  select(
    net_migration_rate_immigrant,
    net_migration_rate_non_immigrant,
    net_migration_rate_global,
    year,
    support_ratio
  )

projection_results_oasr_combined <- historical_oasr_expanded %>%
  bind_rows(projection_results_oasr) %>%
  arrange(net_migration_rate_immigrant, year)

plot_start_year_oasr <- ifelse(nrow(historical_oasr) > 0, min(historical_oasr$year), start_year)

# build old-age support ratio plot
plot_oasr_time <- plot_rate_time_series(
  data = projection_results_oasr_combined,
  value_col = "support_ratio",
  plot_title = "Nombre de personnes entre 15 et 64 ans par personne de plus de 65 ans",
  y_label = "Nombre de personnes entre 15 et 64 ans par personne de plus de 65 ans",
  start_year = plot_start_year_oasr,
  end_year = end_year,
  highlighted_rate = avg_net_migration_rate_immigrant
) +
  geom_vline(
    xintercept = start_year,
    linetype = "dashed",
    color = "grey40"
  )

# save old-age support ratio plot
ggsave(
  filename = paste0(results_dir, "/oasr_over_time_by_migration.png"),
  plot = plot_oasr_time,
  width = 18,
  height = 12
)

# build employed support ratio plot
plot_employed_time <- plot_rate_time_series(
  data = projection_results_employed,
  value_col = "support_ratio",
  plot_title = "Nombre de personnes entre 15 et 64 ans qui ont un emploi par personne de plus de 65 ans en fonction du taux d'immigration nette des immigrés",
  y_label = "Nombre de personnes entre 15 et 64 ans qui ont un emploi par personne de plus de 65 ans",
  start_year = start_year,
  end_year = end_year,
  highlighted_rate = avg_net_migration_rate_immigrant
)

# save employed support ratio plot
ggsave(
  filename = paste0(results_dir, "/employed_support_ratio_over_time_by_migration.png"),
  plot = plot_employed_time,
  width = 18,
  height = 12
)

# build replacement rate plot for fixed contribution rate
plot_replacement_rate <- plot_rate_time_series(
  data = replacement_rate_series,
  value_col = "replacement_rate",
  plot_title = "Taux de remplacement net en fonction du taux d'immigration nette des immigrés",
  y_label = "Taux de remplacement net (ρ)",
  start_year = start_year,
  end_year = end_year,
  highlighted_rate = avg_net_migration_rate_immigrant
) +
  scale_y_continuous(labels = scales::percent)

# save replacement rate plot
ggsave(
  filename = paste0(results_dir, "/replacement_rate_over_time_by_migration.png"),
  plot = plot_replacement_rate,
  width = 18,
  height = 12
)

# build contribution rate plot for fixed replacement rate
plot_contribution_rate <- plot_rate_time_series(
  data = contribution_rate_series,
  value_col = "contribution_rate",
  plot_title = "Taux de cotisation en fonction du taux d'immigration nette des immigrés",
  y_label = "Taux de cotisation (τ)",
  start_year = start_year,
  end_year = end_year,
  highlighted_rate = avg_net_migration_rate_immigrant
) +
  scale_y_continuous(labels = scales::percent)

# save contribution rate plot
ggsave(
  filename = paste0(results_dir, "/contribution_rate_over_time_by_migration.png"),
  plot = plot_contribution_rate,
  width = 18,
  height = 12
)
