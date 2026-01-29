#====Packages====
library(tidyverse)
library(lubridate)
library(car)
library(agricolae)
library(gt)
#====Function====
# Fix na txt
fix.na <- function(data){
  na_targets <- c("na", "NA", "n/a", "N/A", "", " ")
  result_fn <- apply(data, 2,function(x)ifelse(x %in% na_targets, NA, x))
  row.names(result_fn) <- row.names(data)
  return(as.data.frame(result_fn))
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
          Q1         = quantile(.data[[col_name]], 0.25)[[1]],
          Q2         = median(.data[[col_name]]),
          Q3         = quantile(.data[[col_name]], 0.75)[[1]],
          IQR        = IQR(.data[[col_name]]),
          .groups    = "drop"
        ) |> 
        mutate(Variable = col_name) |> 
        select(Variable, everything())
    })
}
#====WorkCode====
# Data cleansing
data_name <- "CRD_test.csv"
factors <- "TREATMENT"
block <- NULL
survey_vars <- c("BACT_N", "BACT_VALUE")


rawdata <- read.csv(file.path("Rawdata", data_name))
data_fix_na <- fix.na(rawdata)
analysis_data <- change.class(data_fix_na, factor_cols = factors, num_cols = survey_vars)


# Descriptive statistics
desc_result <- do.call(rbind,
                       stat.desc(analysis_data, 
                                 treament_cols = factors, 
                                 observation_cols = survey_vars))

options(contrasts = c("contr.sum", "contr.poly"))

# desc_table
desc_result |> 
  gt(groupname_col = 'Variable', rowname_col = "TREATMENT") |> 
  tab_header(title = "Descriptive statistics table") |> 
  fmt_number(columns = where(is.numeric), decimals = 4) |> 
  sub_missing()


str(analysis_data)

for(i in seq_along(survey_vars)){
  var_name <- survey_vars[i]
  
  # ANOVA test
  formula_obj <- formula.anova(var_name, factors, block)
  formula_mode <- lm(formula_obj, analysis_data)
  anova_table <- Anova(formula_mode, type = 3)
  
  # ANOVA_table
  tab_anova <- anova_table |>
    as.data.frame() |>
    rownames_to_column("Source") |>
    gt() |>
    tab_header(title = "Type-III SS ANOVA", subtitle = var_name) |>
    fmt_number(columns = 2:5, decimals = 4)
  print(tab_anova) 
  
  
  
  # LSD test
  for (f_name in factors) {
    df_e <- anova_table["Residuals", "Df"]
    ms_e <- anova_table["Residuals", "Sum Sq"] / df_e
    
    lsd_res <- LSD.test(formula_mode, f_name, DFerror = df_e, MSerror = ms_e)
    
    tab_lsd <- lsd_res$groups |>
      rownames_to_column(f_name) |>
      gt() |>
      tab_header(title = "LSD Test", subtitle = paste(var_name, "by", f_name)) |>
      fmt_number(columns = 2, decimals = 4)
    print(tab_lsd)
  }
}