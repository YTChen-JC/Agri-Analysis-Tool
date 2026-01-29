#====Packages====
library(tidyverse)
library(lubridate)
library(car)
library(agricolae)
library(gt)
#====Function====

# Standardize various missing value
fix.na <- function(data){
  na_targets <- c("na", "NA", "n/a", "N/A", "", " ")
  result_fn <- apply(data, 2,function(x)ifelse(x %in% na_targets, NA, x))
  row.names(result_fn) <- row.names(data)
  return(as.data.frame(result_fn))
}

# Fix _settings.yaml NULL value
fix.null <- function(x) {
  if (is.null(x) || x == "NULL" || x == "") return(NULL)
  return(x)
}

# Change Factors and Survey var class
change.class <- function(data, date_cols = NULL, factor_cols = NULL , num_cols = NULL) {
  
  actions <- list(
    list(fun = ymd, cols = date_cols),
    list(fun = as.factor, cols = factor_cols),
    list(fun = as.numeric, cols = num_cols)
  )
  
  result_fn <- actions |> 
    keep(\(item) !is.null(item$cols)) |> 
    reduce(\(df, item) {
      df |> mutate(across(all_of(item$cols), item$fun))
      }, .init = data)
  
  return(result_fn)
}

# Set anova formula
formula.anova <- function(observation_y, treament_x, block_b = NULL) {
  treament_part <- paste(treament_x, collapse = " * ")
  if (is.null(block_b)) {
    result_fn <- paste0(observation_y, " ~ ", treament_part)
  } else {
    result_fn <- paste0(observation_y, " ~ ", block_b, " + ", treament_part)
  }
  return(as.formula(result_fn))
}

# Calculation descriptive statistics
stat.desc <- function(data, treament_cols = NULL, observation_cols = NULL){
  observation_cols |> 
    set_names() |> 
    map(\(col_name) {
      data |> 
        drop_na(all_of(col_name)) |>  
        group_by(across(all_of(treament_cols))) |> 
        summarise(
          Mean       = mean(.data[[col_name]]),
          SD         = sd(.data[[col_name]]),
          N          = n(),
          SE         = SD / sqrt(N),
          CI95_L     = Mean - qt(0.975, df = N - 1) * SE,
          CI95_U     = Mean + qt(0.975, df = N - 1) * SE,
          Min        = min(.data[[col_name]]),
          Max        = max(.data[[col_name]]),
          q25        = quantile(.data[[col_name]], 0.25)[[1]],
          Median     = median(.data[[col_name]]),
          q75        = quantile(.data[[col_name]], 0.75)[[1]],
          IQR        = IQR(.data[[col_name]]),
          .groups    = "drop"
        ) |> 
        mutate(Variable = col_name) |> 
        select(Variable, everything())
    })
}

# gt packages table style
style.my_gt <- function(gt_obj, tab_title = NULL, sub_title = NULL) {
  gt_obj |> 
    tab_header(title = tab_title, subtitle = sub_title) |> 
    fmt_number(columns = where(is.numeric), decimals = 4) |> 
    sub_missing(missing_text = "—") |>
    tab_options(
      table.width = pct(75),
      table.font.size = px(16),
      data_row.padding = px(5)
    )
}

# ggplot packages table style
style.my_ggplot <- function(){
  theme(
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank(),
    panel.grid.major = element_line(colour = "gray30"),
    axis.title = element_text(size = 16, family="serif"),
    axis.text  = element_text(size = 14, color = "black", family="serif"),
    strip.text = element_text(size = 14, family="serif"),
    legend.key.size = unit(2, "cm"),
    legend.title = element_text(colour = "black", size = 16, family = "serif"),
    legend.text = element_text(colour = "black", size = 14, family = "serif"),
    plot.background = element_rect(fill = "transparent", colour = NA),
    panel.background = element_rect(fill = "transparent"),
    legend.background = element_rect(fill = "transparent")
  )
}





