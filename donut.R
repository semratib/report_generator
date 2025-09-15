prep_donut_data <- function(){

library(billionaiRe)
library(openxlsx)
library(gt)

# load a specific version of the triple billion summary data
# the file will not be re-downloaded if it already exists
export_version <- "2024-03-26-10-06"
source_file <- str_glue("3B/Gold/Summary/{export_version}_summary.parquet")
local_file <- str_glue("input/{basename(source_file)}")
# if (file.exists(local_file)) {
#   message(str_glue("Using existing local 3B summary file: {basename(source_file)}"))
# } else {
#   message(str_glue("Loading 3B summary file from WHDH: {basename(source_file)}"))
#   whdh::download_from_data_lake(data_lake_name = billionaiRe::get_data_lake_name(),
#                                 source_path = source_file,
#                                 destination_path = local_file)
# }

str_date <- format(Sys.time(), "%Y.%m.%d")
# table_dat <- arrow::read_parquet(local_file, as_data_frame = FALSE) %>%
table_dat <- read.csv("input/2024-03-26-10-06_for2018_2030.csv") %>%
  filter(scenario == "baseline") %>%
  collect()

sdg_goals <- readxl::read_xlsx(path = "input/GPW13_3B_data_with_SDG_Acceleration_scenarios_indicator_update_18.11.xlsx") %>%
  rename(ind = `GPW13 indicator code`, sdg_2030_goal = `2030 (SDG targets)`) %>%
  left_join(billionaiRe::indicator_df, by = "ind") %>%
  select(ind, sdg_2030_goal)

# Indicator metadata. Function `get_ind_metadata()` was failing for me on large table sizes.
ind_metadata <- billionaiRe::indicator_df %>%
  select(ind, sdg, short_name, small_is_best, unit_raw, unit_transformed)

export_dat <- table_dat %>%
  left_join(ind_metadata, by = "ind") %>%
  select(
    aggregation_level,
    aggregate_id,
    year,
    ind,
    billion,
    name = short_name,
    units = unit_raw,
    sdg,
    value = raw_value_mean,
    lower = raw_value_0.05,
    upper = raw_value_0.95
  )

joined <- full_join(sdg_goals, export_dat, by = c("ind"))

transformed_inds <- c("prevent", "hep_idx")

transform_export_dat <- table_dat %>%
  left_join(ind_metadata, by = "ind") %>%
  mutate(value = case_when(ind %in% transformed_inds ~ transform_value_mean, .default = raw_value_mean),
         lower = case_when(ind %in% transformed_inds ~ transform_value_0.05, .default = raw_value_0.05),
         upper = case_when(ind %in% transformed_inds ~ transform_value_0.95, .default = raw_value_0.95),
         units = case_when(ind %in% transformed_inds ~ unit_transformed, .default = unit_raw)) %>%
  select(
    aggregation_level,
    aggregate_id,
    year,
    ind,
    billion,
    name = short_name,
    units,
    small_is_best,
    sdg,
    value,
    lower,
    upper
  ) %>%
  full_join(sdg_goals, by = c("ind")) %>%
  filter(!(ind == "espar" & billion == "uhc")) %>%
  mutate(billion = case_when(ind == "espar" ~ "uhc/hep", .default = billion))

exclude_indicators <-
  c("water_urban",
    "water_rural",
    "hpop_sanitation_rural",
    "hpop_sanitation_urban",
    "doctors",
    "nurses",
    "fh",
    "measles",
    "meningitis",
    "polio",
    "surviving_infants",
    "yellow_fever",
    "hpop_healthier",
    "hep_idx",
    "uhc_sm_unadjusted",
    "population",
    "prop_acc_ess_serv"
  )

filtered_indicator_values <- transform_export_dat %>%
  mutate(sdg = case_when(str_starts(sdg, "SDG") ~ sdg, .default = NA_character_)) %>%
  rename(indicator_name = name,
         gpw13_indicator_code = ind,
         sdg_code = sdg) %>%
  filter(
    !str_starts(gpw13_indicator_code, "hpop_healthier_"),
    !str_detect(gpw13_indicator_code, "uhc_billion"),
    !str_detect(gpw13_indicator_code, "routine"),
    !str_detect(gpw13_indicator_code, "campaign"),
    !gpw13_indicator_code %in% exclude_indicators
  )

return(filtered_indicator_values)
}

make_sdg_table <- function(filtered_data, level){

  indicator_values <- filtered_data %>%
    filter(year %in% c(2018, 2030)) %>%
    filter(aggregate_id == level) %>%
    select(-all_of(c("lower", "upper"))) %>%
    pivot_wider(
      names_from = year,
      values_from = value,
      names_prefix = "mean_value_",
    ) %>%
    mutate(`percentage_change_2018-2030` = 100 * (mean_value_2030 - mean_value_2018) / mean_value_2018,
           within_10p_target = case_when(
             small_is_best ~ mean_value_2030 <= sdg_2030_goal + 0.1 * sdg_2030_goal,
             TRUE ~ mean_value_2030 >= sdg_2030_goal - 0.1 * sdg_2030_goal
           ),
           forecast_likely_exceed_target = case_when(
             small_is_best ~ mean_value_2030 <= sdg_2030_goal,
             TRUE ~  mean_value_2030 >= sdg_2030_goal
           ),
           ach = case_when(forecast_likely_exceed_target ~ "Likely Achieve by 2030",
                                                  within_10p_target ~ "Won't Achieve by 2030, but within 10% of target",
                                                  !forecast_likely_exceed_target ~ "Won't Achieve by 2030",
                                                  .default = ""),
           mean_value_2018 = round(mean_value_2018, 0),
           mean_value_2030 = round(mean_value_2030, 0),
           `percentage_change_2018-2030` = round(`percentage_change_2018-2030`, 0)) %>%
    select(
      aggregation_level,
      aggregate_id,
      billion,
      indicator_name,
      gpw13_indicator_code,
      sdg_code,
      sdg_2030_goal,
      mean_value_2018,
      mean_value_2030,
      `percentage_change_2018-2030`,
      ach
    )

  global_dat <- indicator_values %>%
    filter(aggregate_id == level) %>%
    select(-all_of(c("aggregation_level"))) %>%
    arrange(sdg_code)

  ind_df <- billionaiRe::indicator_df %>%
    select(gpw13_indicator_code = ind, order) %>%
    mutate(order = ifelse(gpw13_indicator_code %in% c("uhc_sm", "asc"), 35, order))

  table_dat <- global_dat %>%
    arrange(desc(billion), sdg_code, indicator_name) %>%
    mutate(
      billion = toupper(billion),
      sdg_2030_goal = as.character(sdg_2030_goal)
    ) %>%
    replace_na(list("sdg_code" = "-", "sdg_2030_goal" = "")) %>%
    left_join(ind_df) %>%
    arrange(order) %>%
    select(
      billion,
      indicator_name,
      sdg_code,
      sdg_2030_goal,
      mean_value_2018,
      mean_value_2030,
      `percentage_change_2018-2030`,
      ach
    ) %>%
    rename(
      Billion = billion,
      Indicator = indicator_name,
      SDG = sdg_code,
      `2030 Target` = sdg_2030_goal,
      `2018` = mean_value_2018,
      `2030` = mean_value_2030,
      `% Change 2018-2030` = `percentage_change_2018-2030`
    ) %>%
    mutate(Indicator = case_when(Indicator == "Child treatment" ~ "Child Health Care Seeking",
                                 Indicator == "Health security" ~ "Preparedness",
                                 .default = Indicator))

  return(table_dat)
}


make_donut_uhc <- function(filtered_data, level, year_pie){

  donut_data <- filtered_data %>%
    filter(billion == "uhc") %>%
    filter(aggregate_id == level) %>%
    filter(year %in% c(year_pie, 2030)) %>%
    mutate(year_ = case_when(year==year_pie ~ "start_year", year==2030 ~ "goal_year")) %>%
    select(aggregate_id, year_, indicator_name, gpw13_indicator_code, billion, value, sdg_2030_goal) %>%
    pivot_wider(names_from = year_, values_from = value) %>%
    mutate(start_year = round(start_year, 0),
           goal_year = round(goal_year, 0)) %>%
    filter(gpw13_indicator_code != "uhc_sm" &
             gpw13_indicator_code != "asc") %>%
    filter(!is.na(start_year)) %>% 
    mutate(indicator_name = case_when(indicator_name == "Child treatment" ~ "Child Health Care Seeking",
                                      indicator_name == "Health security" ~ "Preparedness",
                                 .default = indicator_name)) %>%
    arrange(goal_year)

  ind <- donut_data$indicator_name

  donut_data$indicator_name <- factor(donut_data$indicator_name, levels = c(ind))

  donut_data$xmin <- 0:(nrow(donut_data)-1)
  donut_data$xmax <- donut_data$xmin + 1
  
  scale_max <- max(donut_data$start_year, donut_data$goal_year, 120)

  get_color_pal <- grDevices::colorRampPalette(RColorBrewer::brewer.pal(9, "Set1"))
  color_pal <- get_color_pal(nrow(donut_data))
  # Draw plot

  donut <- ggplot(data = donut_data) +
    geom_rect(aes(xmin = xmin, xmax = xmax,
                  ymin = 0, ymax = goal_year,
                  fill=indicator_name), alpha=0.4) +
    geom_rect(aes(xmin = xmin, xmax = xmax,
                  ymin = 0, ymax = start_year,
                  fill=indicator_name)) +
    geom_rect(aes(xmin = xmin, xmax = xmax,
                  ymin = sdg_2030_goal, ymax = sdg_2030_goal,
                  color = indicator_name), fill = "white", alpha=0, show.legend = FALSE) +

    geom_text(data = donut_data %>% filter(row_number()<=4),
              aes(label = round(start_year, digits = 0), x = xmin+0.5, y = start_year/2), size = 2) +
    geom_text(data = donut_data %>% filter(row_number()>4),
              aes(label = round(start_year, digits = 0), x = xmin+0.5, y = 30), size = 2) +
    # geom_text(aes(label = round(start_year, digits = 0), x = xmin+0.5, y = start_year/2), size = 2) +
    # geom_text(aes(label = round(goal_year, digits = 0), x = xmin+0.5, y = goal_year), size = 2.5, color = "blue") +

    geom_text(data = donut_data %>% filter(row_number()==nrow(donut_data)),
              aes(label = paste("2030 Target: ", sdg_2030_goal),
                  x = xmin+0.5, y = sdg_2030_goal+10),
              size = 3, fontface = "bold.italic",
              hjust = 0.8
    ) +

    geom_text(data = donut_data %>% filter(row_number()!=nrow(donut_data)),
              aes(label =sdg_2030_goal,
                  x = xmin+0.5, y = sdg_2030_goal+6),
              size = 3, fontface = "bold.italic") +

    coord_polar() +
    theme_void()+
    scale_y_continuous(limits = c(-20, scale_max))+
    labs(title = str_wrap("The lines along the perimeter are the 2030 targets for each indicator, with the values presented in bold italic font.
                           The solid areas are the 2018 baseline values, these values are presented within the pie chart.
                          The lightly shaded areas are the 2030 forecasts.", 140)
    )+
    theme(legend.position = "bottom",
          legend.text = element_text(size = 8),
          plot.margin = unit(c(0, 0, 0, 0), "cm"),
          plot.title = element_text(size = 8)
    ) +
    scale_fill_manual(values = color_pal) +
    scale_color_manual(values = color_pal) +
    labs(fill = "") +
    guides(fill = guide_legend(
      ncol = 3,
      byrow = FALSE,
      override.aes = list(size = 0.75)))

  print(donut)
}

make_donut_hpop <- function(donut_data){

  get_color_pal <- grDevices::colorRampPalette(RColorBrewer::brewer.pal(9, "Set1"))
  color_pal <- get_color_pal(nrow(donut_data))
  # Draw plot

  donut <- ggplot(data = donut_data) +

    # geom_rect(aes(xmin = xmin, xmax = xmax,
    #               ymin = 0, ymax = goal_year,
    #               fill=indicator_name), alpha=0.4) +
    # geom_rect(aes(xmin = xmin, xmax = xmax,
    #               ymin = 0, ymax = start_year,
    #               fill=indicator_name)) +
    # geom_rect(aes(xmin = xmin, xmax = xmax,
    #               ymin = sdg_2030_goal, ymax = sdg_2030_goal,
    #               color = indicator_name), fill = "white", alpha=0, show.legend = FALSE) +

    geom_rect(aes(xmin = xmin, xmax = xmax,
                  ymin = 0, ymax = goal_year,
                  fill=indicator_name), alpha=0.4) +
    geom_rect(aes(xmin = xmin, xmax = xmax,
                  ymin = 0, ymax = sdg_2030_goal,
                  fill=indicator_name)) +
    geom_rect(aes(xmin = xmin, xmax = xmax,
                  ymin = start_year, ymax = start_year,
                  color = indicator_name), fill = "white", alpha=0, show.legend = FALSE) +

    # scale_y_continuous(trans = "reverse")+
    coord_polar() +
    scale_y_continuous(limits = c(-30, 140))+
    theme_void()

    geom_text(aes(label = round(start_year, digits = 0), x = xmin+0.5, y = start_year/2), size = 2) +

    geom_text(data = donut_data %>% filter(row_number()==nrow(donut_data)-1),
              aes(label = paste("2030 Target: ", sdg_2030_goal),
                  x = xmin+0.5, y = sdg_2030_goal+10),
              size = 2, fontface = "bold.italic",
    ) +

    geom_text(data = donut_data %>% filter(row_number()!=nrow(donut_data)-1),
              aes(label =sdg_2030_goal,
                  x = xmin+0.5, y = sdg_2030_goal+6),
              size = 2, fontface = "bold.italic") +

    coord_polar() +
    theme_void()+
    # scale_y_continuous(limits = c(-20, 110))+
    labs(subtitle = str_wrap("The lines along the perimeter are the 2030 targets for each indicator, with the values presented in bold italic font.
                           The solid areas are the 2018 baseline values, these values are presented within the pie chart. The lightly shaded areas are the 2030 forecasts.", 110),
    )+
    theme(legend.position = "bottom",
          legend.text = element_text(size = 7),
          plot.margin = unit(c(-1, 0, 0.8, 0), "cm"),
          plot.subtitle = element_text(hjust =0.5, vjust=-270, size = 7),
    ) +
    scale_fill_manual(values = color_pal) +
    scale_color_manual(values = color_pal) +
    labs(fill = "") +
    guides(fill = guide_legend(
      ncol = 3,
      byrow = FALSE))

  return(donut)
}
