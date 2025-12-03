

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.6af625ca-599c-436b-91b7-7341bbbc6a49"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
Met_nr <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(tidyr)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) #|
        #(weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1) |
        #(weight_before_semaglutide == 1 & weight_after_semaglutide == 1) #|
        #(weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1)
        ) %>%
  mutate(med = "met")

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id")
return(df)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.e5e96e65-e94b-4d25-8b65-52f21e48238b"),
    processed_data=Input(rid="ri.foundry.main.dataset.156d66b6-afaf-4016-b26c-954f83fe0f86")
)
Model_controlled_covid_multi_med_new <- function(processed_data) {
  library(dplyr)
  library(ggplot2)
  library(lme4)
  library(splines2)
  library(mvtnorm)
  
  data <- processed_data %>%
  mutate(
    med_group_final = factor(med_group_final, levels = c("met", "tir", "sema", "sglt")),
    COVID_status = factor(COVID_status, levels = c("before_covid", "after_covid"))
  )
  
  time_range <- range(data$relative_time, na.rm = TRUE)

  #spline_terms <- function(x, knot, boundary) {
  #  s <- bSpline(x, knots = knot, degree = 1, Boundary.knots = boundary)
  #  colnames(s) <- paste0("spline_knot", knot, "_", seq_len(ncol(s)))
  #  return(s[, 1:2]) 
  #}

  #s0 <- spline_terms(data$relative_time, 0, boundary = time_range)
  #s3 <- spline_terms(data$relative_time, 3, boundary = time_range)
  #s6 <- spline_terms(data$relative_time, 6, boundary = time_range)
  #data <- cbind(data, s0, s3, s6)
  #spline_names <- c(colnames(s0), colnames(s3), colnames(s6))

  #model_formula <- as.formula(paste(
  #  "avg_weight ~ COVID_status + med_group_final_final * relative_time +",
  #  paste(spline_names, collapse = " + "),
  #  "+ (1 | person_id / subclass)"
  #))

  data <- data %>%
    mutate(
      seg_0 = pmax(0, pmin(relative_time, 3)) * (relative_time > 0),  
      seg_3 = pmax(0, pmin(relative_time - 3, 3)) * (relative_time > 3), 
      seg_6 = pmax(0, relative_time - 6)
    )
  
  model_formula <- avg_weight ~ COVID_status + relative_time + med_group_final +
    seg_0 + seg_3 + seg_6 +
    med_group_final * seg_0 + med_group_final * seg_3 + med_group_final * seg_6 +
    (1 | person_id/subclass)
  
  # model
  model <- lmer(model_formula, data = data)

  print(summary(model))
  
  coef_summary <- summary(model)$coefficients
  conf_intervals <- confint(model, level = 0.95, method = "Wald")
  matching_rows <- intersect(rownames(conf_intervals), rownames(coef_summary))
  coef_df <- data.frame(
    Coefficient = matching_rows,
    Estimate = coef_summary[matching_rows, 1],
    `CI Lower` = conf_intervals[matching_rows, 1],
    `CI Upper` = conf_intervals[matching_rows, 2]
  )
 print(coef_df)
 
 # prediction
 new_data <- expand.grid(
  person_id = 1,
  subclass  = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1),
  med_group_final = levels(data$med_group_final),
  COVID_status = levels(data$COVID_status)
)

new_data <- new_data %>%
  mutate(
    seg_0 = pmax(0, pmin(relative_time, 3)) * (relative_time > 0),
    seg_3 = pmax(0, pmin(relative_time - 3, 3)) * (relative_time > 3),
    seg_6 = pmax(0, relative_time - 6)
  )

mf <- model@frame
new_data$med_group_final          <- factor(new_data$med_group_final, levels = levels(mf$med_group_final))
new_data$COVID_status <- factor(new_data$COVID_status, levels = levels(mf$COVID_status))
new_data <- dplyr::filter(new_data, !is.na(med_group_final), !is.na(COVID_status))
rhs <- reformulate(attr(terms(model), "term.labels"))

contr <- tryCatch(model@contrasts, error = function(e) NULL)
X <- model.matrix(rhs, new_data, contrasts.arg = contr)

b  <- lme4::fixef(model)
X <- X[, names(b), drop = FALSE]
new_data$fitted_values <- as.numeric(X %*% b)

Vb <- as.matrix(vcov(model))
R  <- chol((Vb + t(Vb))/2)
nsim <- 2000
Z <- matrix(rnorm(nsim * length(b)), nsim)
B <- sweep(Z %*% R, 2, b, `+`) 
pred_mat <- X %*% t(B)

#new_data$conf_low  <- apply(pred_mat, 1, quantile, 0.025)
#new_data$conf_high <- apply(pred_mat, 1, quantile, 0.975)

grp  <- interaction(new_data$med_group_final, new_data$relative_time, drop = TRUE)
gidx <- as.integer(grp)

gcounts <- tabulate(gidx, nbins = max(gidx))

pred_mat_avg <- rowsum(pred_mat, gidx, reorder = TRUE)
pred_mat_avg <- pred_mat_avg / gcounts

fitted_avg <- rowsum(new_data$fitted_values, gidx, reorder = TRUE) / gcounts
fitted_avg <- as.numeric(fitted_avg)

u <- vapply(sort(unique(gidx)), function(g) which(gidx == g)[1], integer(1))
key_df <- new_data[u, c("med_group_final", "relative_time")]

avg_data <- dplyr::tibble(
  med_group_final = key_df$med_group_final,
  relative_time   = key_df$relative_time,
  fitted_values   = fitted_avg,
  conf_low        = apply(pred_mat_avg, 1, quantile, 0.025),
  conf_high       = apply(pred_mat_avg, 1, quantile, 0.975)
) %>%
  dplyr::mutate(med_group_final = dplyr::recode(med_group_final,
    "met"  = "Metformin",
    "tir"  = "Tirzepatide",
    "sema" = "Semaglutide",
    "sglt" = "SGLT2"
  )) %>%
  dplyr::arrange(med_group_final, relative_time)

  p <- ggplot(avg_data, aes(x = relative_time, y = fitted_values, color = med_group_final)) +
    geom_line(size = 1.2) +
    geom_ribbon(aes(ymin = conf_low, ymax = conf_high, fill = med_group_final), alpha = 0.2, color = NA) +
    labs(
      x = "Time Relative to Drug Initiation (Months)",
      y = "Predicted Body Weight",
      color = "Medication Group",
      fill = "Medication Group",
      title = "Predicted Body Weight Over Time by Medication (Adjusted for COVID Status)"
    ) +
    scale_color_brewer(palette = "Dark2") +
    scale_fill_brewer(palette = "Dark2") +
    theme_minimal(base_size = 16) +
    theme(
      legend.position = "right",
      plot.title = element_text(size = 20, face = "bold"),
      axis.title = element_text(size = 18),
      axis.text = element_text(size = 14),
      legend.text = element_text(size = 14)
    )

  print(p)
  return(coef_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.1cbfdec5-0ff0-4ee9-b823-6b7acacab6d3"),
    processed_data_female_hiv=Input(rid="ri.foundry.main.dataset.665569cb-ccb9-41b5-a91c-66bc5249b625")
)
Model_controlled_covid_multi_med_new_female_hiv <- function(processed_data_female_hiv) {
  library(dplyr)
  library(ggplot2)
  library(lme4)
  library(splines2)
  library(mvtnorm)
  
  data <- processed_data_female_hiv %>%
  mutate(
    med_group_final = factor(med_group_final, levels = c("met", "tir", "sema", "sglt")),
    COVID_status = factor(COVID_status, levels = c("before_covid", "after_covid"))
  )
  
  time_range <- range(data$relative_time, na.rm = TRUE)

  #spline_terms <- function(x, knot, boundary) {
  #  s <- bSpline(x, knots = knot, degree = 1, Boundary.knots = boundary)
  #  colnames(s) <- paste0("spline_knot", knot, "_", seq_len(ncol(s)))
  #  return(s[, 1:2]) 
  #}

  #s0 <- spline_terms(data$relative_time, 0, boundary = time_range)
  #s3 <- spline_terms(data$relative_time, 3, boundary = time_range)
  #s6 <- spline_terms(data$relative_time, 6, boundary = time_range)
  #data <- cbind(data, s0, s3, s6)
  #spline_names <- c(colnames(s0), colnames(s3), colnames(s6))

  #model_formula <- as.formula(paste(
  #  "avg_weight ~ COVID_status + med_group_final_final * relative_time +",
  #  paste(spline_names, collapse = " + "),
  #  "+ (1 | person_id / subclass)"
  #))

  data <- data %>%
    mutate(
      seg_0 = pmax(0, pmin(relative_time, 3)) * (relative_time > 0),  
      seg_3 = pmax(0, pmin(relative_time - 3, 3)) * (relative_time > 3), 
      seg_6 = pmax(0, relative_time - 6)
    )
  
  model_formula <- avg_weight ~ COVID_status + relative_time + med_group_final +
    seg_0 + seg_3 + seg_6 +
    med_group_final * seg_0 + med_group_final * seg_3 + med_group_final * seg_6 +
    (1 | person_id/subclass)
  
  # model
  model <- lmer(model_formula, data = data)

  print(summary(model))
  
  coef_summary <- summary(model)$coefficients
  conf_intervals <- confint(model, level = 0.95, method = "Wald")
  matching_rows <- intersect(rownames(conf_intervals), rownames(coef_summary))
  coef_df <- data.frame(
    Coefficient = matching_rows,
    Estimate = coef_summary[matching_rows, 1],
    `CI Lower` = conf_intervals[matching_rows, 1],
    `CI Upper` = conf_intervals[matching_rows, 2]
  )
 print(coef_df)
 
 # prediction
 new_data <- expand.grid(
  person_id = 1,
  subclass  = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1),
  med_group_final = levels(data$med_group_final),
  COVID_status = levels(data$COVID_status)
)

new_data <- new_data %>%
  mutate(
    seg_0 = pmax(0, pmin(relative_time, 3)) * (relative_time > 0),
    seg_3 = pmax(0, pmin(relative_time - 3, 3)) * (relative_time > 3),
    seg_6 = pmax(0, relative_time - 6)
  )

mf <- model@frame
new_data$med_group_final          <- factor(new_data$med_group_final, levels = levels(mf$med_group_final))
new_data$COVID_status <- factor(new_data$COVID_status, levels = levels(mf$COVID_status))
new_data <- dplyr::filter(new_data, !is.na(med_group_final), !is.na(COVID_status))
rhs <- reformulate(attr(terms(model), "term.labels"))

contr <- tryCatch(model@contrasts, error = function(e) NULL)
X <- model.matrix(rhs, new_data, contrasts.arg = contr)

b  <- lme4::fixef(model)
X <- X[, names(b), drop = FALSE]
new_data$fitted_values <- as.numeric(X %*% b)

Vb <- as.matrix(vcov(model))
R  <- chol((Vb + t(Vb))/2)
nsim <- 2000
Z <- matrix(rnorm(nsim * length(b)), nsim)
B <- sweep(Z %*% R, 2, b, `+`) 
pred_mat <- X %*% t(B)

#new_data$conf_low  <- apply(pred_mat, 1, quantile, 0.025)
#new_data$conf_high <- apply(pred_mat, 1, quantile, 0.975)

grp  <- interaction(new_data$med_group_final, new_data$relative_time, drop = TRUE)
gidx <- as.integer(grp)

gcounts <- tabulate(gidx, nbins = max(gidx))

pred_mat_avg <- rowsum(pred_mat, gidx, reorder = TRUE)
pred_mat_avg <- pred_mat_avg / gcounts

fitted_avg <- rowsum(new_data$fitted_values, gidx, reorder = TRUE) / gcounts
fitted_avg <- as.numeric(fitted_avg)

u <- vapply(sort(unique(gidx)), function(g) which(gidx == g)[1], integer(1))
key_df <- new_data[u, c("med_group_final", "relative_time")]

avg_data <- dplyr::tibble(
  med_group_final = key_df$med_group_final,
  relative_time   = key_df$relative_time,
  fitted_values   = fitted_avg,
  conf_low        = apply(pred_mat_avg, 1, quantile, 0.025),
  conf_high       = apply(pred_mat_avg, 1, quantile, 0.975)
) %>%
  dplyr::mutate(med_group_final = dplyr::recode(med_group_final,
    "met"  = "Metformin",
    "tir"  = "Tirzepatide",
    "sema" = "Semaglutide",
    "sglt" = "SGLT2"
  )) %>%
  dplyr::arrange(med_group_final, relative_time)

  p <- ggplot(avg_data, aes(x = relative_time, y = fitted_values, color = med_group_final)) +
    geom_line(size = 1.2) +
    geom_ribbon(aes(ymin = conf_low, ymax = conf_high, fill = med_group_final), alpha = 0.2, color = NA) +
    labs(
      x = "Time Relative to Drug Initiation (Months)",
      y = "Predicted Body Weight",
      color = "Medication Group",
      fill = "Medication Group",
      title = "Predicted Body Weight Over Time by Medication (Adjusted for COVID Status)"
    ) +
    scale_color_brewer(palette = "Dark2") +
    scale_fill_brewer(palette = "Dark2") +
    theme_minimal(base_size = 16) +
    theme(
      legend.position = "right",
      plot.title = element_text(size = 20, face = "bold"),
      axis.title = element_text(size = 18),
      axis.text = element_text(size = 14),
      legend.text = element_text(size = 14)
    )

  print(p)
  return(coef_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.bc6ce35e-0824-47c1-a2d8-352e7069c6ab"),
    processed_data_female_nonhiv=Input(rid="ri.foundry.main.dataset.de8997be-72fc-45d1-a6a5-2deaf0067563")
)
Model_controlled_covid_multi_med_new_female_nonhiv <- function(processed_data_female_nonhiv) {
  library(dplyr)
  library(ggplot2)
  library(lme4)
  library(splines2)
  library(mvtnorm)
  
  data <- processed_data_female_nonhiv %>%
  mutate(
    med_group_final = factor(med_group_final, levels = c("met", "tir", "sema", "sglt")),
    COVID_status = factor(COVID_status, levels = c("before_covid", "after_covid"))
  )
  
  time_range <- range(data$relative_time, na.rm = TRUE)

  #spline_terms <- function(x, knot, boundary) {
  #  s <- bSpline(x, knots = knot, degree = 1, Boundary.knots = boundary)
  #  colnames(s) <- paste0("spline_knot", knot, "_", seq_len(ncol(s)))
  #  return(s[, 1:2]) 
  #}

  #s0 <- spline_terms(data$relative_time, 0, boundary = time_range)
  #s3 <- spline_terms(data$relative_time, 3, boundary = time_range)
  #s6 <- spline_terms(data$relative_time, 6, boundary = time_range)
  #data <- cbind(data, s0, s3, s6)
  #spline_names <- c(colnames(s0), colnames(s3), colnames(s6))

  #model_formula <- as.formula(paste(
  #  "avg_weight ~ COVID_status + med_group_final_final * relative_time +",
  #  paste(spline_names, collapse = " + "),
  #  "+ (1 | person_id / subclass)"
  #))

  data <- data %>%
    mutate(
      seg_0 = pmax(0, pmin(relative_time, 3)) * (relative_time > 0),  
      seg_3 = pmax(0, pmin(relative_time - 3, 3)) * (relative_time > 3), 
      seg_6 = pmax(0, relative_time - 6)
    )
  
  model_formula <- avg_weight ~ COVID_status + relative_time + med_group_final +
    seg_0 + seg_3 + seg_6 +
    med_group_final * seg_0 + med_group_final * seg_3 + med_group_final * seg_6 +
    (1 | person_id/subclass)
  
  # model
  model <- lmer(model_formula, data = data)

  print(summary(model))
  
  coef_summary <- summary(model)$coefficients
  conf_intervals <- confint(model, level = 0.95, method = "Wald")
  matching_rows <- intersect(rownames(conf_intervals), rownames(coef_summary))
  coef_df <- data.frame(
    Coefficient = matching_rows,
    Estimate = coef_summary[matching_rows, 1],
    `CI Lower` = conf_intervals[matching_rows, 1],
    `CI Upper` = conf_intervals[matching_rows, 2]
  )
 print(coef_df)
 
 # prediction
 new_data <- expand.grid(
  person_id = 1,
  subclass  = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1),
  med_group_final = levels(data$med_group_final),
  COVID_status = levels(data$COVID_status)
)

new_data <- new_data %>%
  mutate(
    seg_0 = pmax(0, pmin(relative_time, 3)) * (relative_time > 0),
    seg_3 = pmax(0, pmin(relative_time - 3, 3)) * (relative_time > 3),
    seg_6 = pmax(0, relative_time - 6)
  )

mf <- model@frame
new_data$med_group_final          <- factor(new_data$med_group_final, levels = levels(mf$med_group_final))
new_data$COVID_status <- factor(new_data$COVID_status, levels = levels(mf$COVID_status))
new_data <- dplyr::filter(new_data, !is.na(med_group_final), !is.na(COVID_status))
rhs <- reformulate(attr(terms(model), "term.labels"))

contr <- tryCatch(model@contrasts, error = function(e) NULL)
X <- model.matrix(rhs, new_data, contrasts.arg = contr)

b  <- lme4::fixef(model)
X <- X[, names(b), drop = FALSE]
new_data$fitted_values <- as.numeric(X %*% b)

Vb <- as.matrix(vcov(model))
R  <- chol((Vb + t(Vb))/2)
nsim <- 2000
Z <- matrix(rnorm(nsim * length(b)), nsim)
B <- sweep(Z %*% R, 2, b, `+`) 
pred_mat <- X %*% t(B)

#new_data$conf_low  <- apply(pred_mat, 1, quantile, 0.025)
#new_data$conf_high <- apply(pred_mat, 1, quantile, 0.975)

grp  <- interaction(new_data$med_group_final, new_data$relative_time, drop = TRUE)
gidx <- as.integer(grp)

gcounts <- tabulate(gidx, nbins = max(gidx))

pred_mat_avg <- rowsum(pred_mat, gidx, reorder = TRUE)
pred_mat_avg <- pred_mat_avg / gcounts

fitted_avg <- rowsum(new_data$fitted_values, gidx, reorder = TRUE) / gcounts
fitted_avg <- as.numeric(fitted_avg)

u <- vapply(sort(unique(gidx)), function(g) which(gidx == g)[1], integer(1))
key_df <- new_data[u, c("med_group_final", "relative_time")]

avg_data <- dplyr::tibble(
  med_group_final = key_df$med_group_final,
  relative_time   = key_df$relative_time,
  fitted_values   = fitted_avg,
  conf_low        = apply(pred_mat_avg, 1, quantile, 0.025),
  conf_high       = apply(pred_mat_avg, 1, quantile, 0.975)
) %>%
  dplyr::mutate(med_group_final = dplyr::recode(med_group_final,
    "met"  = "Metformin",
    "tir"  = "Tirzepatide",
    "sema" = "Semaglutide",
    "sglt" = "SGLT2"
  )) %>%
  dplyr::arrange(med_group_final, relative_time)

  p <- ggplot(avg_data, aes(x = relative_time, y = fitted_values, color = med_group_final)) +
    geom_line(size = 1.2) +
    geom_ribbon(aes(ymin = conf_low, ymax = conf_high, fill = med_group_final), alpha = 0.2, color = NA) +
    labs(
      x = "Time Relative to Drug Initiation (Months)",
      y = "Predicted Body Weight",
      color = "Medication Group",
      fill = "Medication Group",
      title = "Predicted Body Weight Over Time by Medication (Adjusted for COVID Status)"
    ) +
    scale_color_brewer(palette = "Dark2") +
    scale_fill_brewer(palette = "Dark2") +
    theme_minimal(base_size = 16) +
    theme(
      legend.position = "right",
      plot.title = element_text(size = 20, face = "bold"),
      axis.title = element_text(size = 18),
      axis.text = element_text(size = 14),
      legend.text = element_text(size = 14)
    )

  print(p)
  return(coef_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.5231ed96-a616-4098-a77d-9cb100583f3f"),
    processed_data_male_hiv=Input(rid="ri.foundry.main.dataset.8df911be-81d6-4aa7-81d1-c0dd00bc527b")
)
Model_controlled_covid_multi_med_new_male_hiv <- function(processed_data_male_hiv) {
  library(dplyr)
  library(ggplot2)
  library(lme4)
  library(splines2)
  library(mvtnorm)
  
  data <- processed_data_male_hiv %>%
  mutate(
    med_group_final = factor(med_group_final, levels = c("met", "tir", "sema", "sglt")),
    COVID_status = factor(COVID_status, levels = c("before_covid", "after_covid"))
  )
  
  time_range <- range(data$relative_time, na.rm = TRUE)

  #spline_terms <- function(x, knot, boundary) {
  #  s <- bSpline(x, knots = knot, degree = 1, Boundary.knots = boundary)
  #  colnames(s) <- paste0("spline_knot", knot, "_", seq_len(ncol(s)))
  #  return(s[, 1:2]) 
  #}

  #s0 <- spline_terms(data$relative_time, 0, boundary = time_range)
  #s3 <- spline_terms(data$relative_time, 3, boundary = time_range)
  #s6 <- spline_terms(data$relative_time, 6, boundary = time_range)
  #data <- cbind(data, s0, s3, s6)
  #spline_names <- c(colnames(s0), colnames(s3), colnames(s6))

  #model_formula <- as.formula(paste(
  #  "avg_weight ~ COVID_status + med_group_final_final * relative_time +",
  #  paste(spline_names, collapse = " + "),
  #  "+ (1 | person_id / subclass)"
  #))

  data <- data %>%
    mutate(
      seg_0 = pmax(0, pmin(relative_time, 3)) * (relative_time > 0),  
      seg_3 = pmax(0, pmin(relative_time - 3, 3)) * (relative_time > 3), 
      seg_6 = pmax(0, relative_time - 6)
    )
  
  model_formula <- avg_weight ~ COVID_status + relative_time + med_group_final +
    seg_0 + seg_3 + seg_6 +
    med_group_final * seg_0 + med_group_final * seg_3 + med_group_final * seg_6 +
    (1 | person_id/subclass)
  
  # model
  model <- lmer(model_formula, data = data)

  print(summary(model))
  
  coef_summary <- summary(model)$coefficients
  conf_intervals <- confint(model, level = 0.95, method = "Wald")
  matching_rows <- intersect(rownames(conf_intervals), rownames(coef_summary))
  coef_df <- data.frame(
    Coefficient = matching_rows,
    Estimate = coef_summary[matching_rows, 1],
    `CI Lower` = conf_intervals[matching_rows, 1],
    `CI Upper` = conf_intervals[matching_rows, 2]
  )
 print(coef_df)
 
 # prediction
 new_data <- expand.grid(
  person_id = 1,
  subclass  = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1),
  med_group_final = levels(data$med_group_final),
  COVID_status = levels(data$COVID_status)
)

new_data <- new_data %>%
  mutate(
    seg_0 = pmax(0, pmin(relative_time, 3)) * (relative_time > 0),
    seg_3 = pmax(0, pmin(relative_time - 3, 3)) * (relative_time > 3),
    seg_6 = pmax(0, relative_time - 6)
  )

mf <- model@frame
new_data$med_group_final          <- factor(new_data$med_group_final, levels = levels(mf$med_group_final))
new_data$COVID_status <- factor(new_data$COVID_status, levels = levels(mf$COVID_status))
new_data <- dplyr::filter(new_data, !is.na(med_group_final), !is.na(COVID_status))
rhs <- reformulate(attr(terms(model), "term.labels"))

contr <- tryCatch(model@contrasts, error = function(e) NULL)
X <- model.matrix(rhs, new_data, contrasts.arg = contr)

b  <- lme4::fixef(model)
X <- X[, names(b), drop = FALSE]
new_data$fitted_values <- as.numeric(X %*% b)

Vb <- as.matrix(vcov(model))
R  <- chol((Vb + t(Vb))/2)
nsim <- 2000
Z <- matrix(rnorm(nsim * length(b)), nsim)
B <- sweep(Z %*% R, 2, b, `+`) 
pred_mat <- X %*% t(B)

#new_data$conf_low  <- apply(pred_mat, 1, quantile, 0.025)
#new_data$conf_high <- apply(pred_mat, 1, quantile, 0.975)

grp  <- interaction(new_data$med_group_final, new_data$relative_time, drop = TRUE)
gidx <- as.integer(grp)

gcounts <- tabulate(gidx, nbins = max(gidx))

pred_mat_avg <- rowsum(pred_mat, gidx, reorder = TRUE)
pred_mat_avg <- pred_mat_avg / gcounts

fitted_avg <- rowsum(new_data$fitted_values, gidx, reorder = TRUE) / gcounts
fitted_avg <- as.numeric(fitted_avg)

u <- vapply(sort(unique(gidx)), function(g) which(gidx == g)[1], integer(1))
key_df <- new_data[u, c("med_group_final", "relative_time")]

avg_data <- dplyr::tibble(
  med_group_final = key_df$med_group_final,
  relative_time   = key_df$relative_time,
  fitted_values   = fitted_avg,
  conf_low        = apply(pred_mat_avg, 1, quantile, 0.025),
  conf_high       = apply(pred_mat_avg, 1, quantile, 0.975)
) %>%
  dplyr::mutate(med_group_final = dplyr::recode(med_group_final,
    "met"  = "Metformin",
    "tir"  = "Tirzepatide",
    "sema" = "Semaglutide",
    "sglt" = "SGLT2"
  )) %>%
  dplyr::arrange(med_group_final, relative_time)

  p <- ggplot(avg_data, aes(x = relative_time, y = fitted_values, color = med_group_final)) +
    geom_line(size = 1.2) +
    geom_ribbon(aes(ymin = conf_low, ymax = conf_high, fill = med_group_final), alpha = 0.2, color = NA) +
    labs(
      x = "Time Relative to Drug Initiation (Months)",
      y = "Predicted Body Weight",
      color = "Medication Group",
      fill = "Medication Group",
      title = "Predicted Body Weight Over Time by Medication (Adjusted for COVID Status)"
    ) +
    scale_color_brewer(palette = "Dark2") +
    scale_fill_brewer(palette = "Dark2") +
    theme_minimal(base_size = 16) +
    theme(
      legend.position = "right",
      plot.title = element_text(size = 20, face = "bold"),
      axis.title = element_text(size = 18),
      axis.text = element_text(size = 14),
      legend.text = element_text(size = 14)
    )

  print(p)
  return(coef_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.6cda1e01-34fb-42e0-a7cd-e789a2d14dc3"),
    processed_data_male_nonhiv=Input(rid="ri.foundry.main.dataset.717c9d6a-c5d7-4fa9-8591-ceea0ab9dbf7")
)
Model_controlled_covid_multi_med_new_male_nonhiv <- function(processed_data_male_nonhiv) {
  library(dplyr)
  library(ggplot2)
  library(lme4)
  library(splines2)
  library(mvtnorm)
  
  data <- processed_data_male_nonhiv %>%
  mutate(
    med_group_final = factor(med_group_final, levels = c("met", "tir", "sema", "sglt")),
    COVID_status = factor(COVID_status, levels = c("before_covid", "after_covid"))
  )
  
  time_range <- range(data$relative_time, na.rm = TRUE)

  #spline_terms <- function(x, knot, boundary) {
  #  s <- bSpline(x, knots = knot, degree = 1, Boundary.knots = boundary)
  #  colnames(s) <- paste0("spline_knot", knot, "_", seq_len(ncol(s)))
  #  return(s[, 1:2]) 
  #}

  #s0 <- spline_terms(data$relative_time, 0, boundary = time_range)
  #s3 <- spline_terms(data$relative_time, 3, boundary = time_range)
  #s6 <- spline_terms(data$relative_time, 6, boundary = time_range)
  #data <- cbind(data, s0, s3, s6)
  #spline_names <- c(colnames(s0), colnames(s3), colnames(s6))

  #model_formula <- as.formula(paste(
  #  "avg_weight ~ COVID_status + med_group_final_final * relative_time +",
  #  paste(spline_names, collapse = " + "),
  #  "+ (1 | person_id / subclass)"
  #))

  data <- data %>%
    mutate(
      seg_0 = pmax(0, pmin(relative_time, 3)) * (relative_time > 0),  
      seg_3 = pmax(0, pmin(relative_time - 3, 3)) * (relative_time > 3), 
      seg_6 = pmax(0, relative_time - 6)
    )
  
  model_formula <- avg_weight ~ COVID_status + relative_time + med_group_final +
    seg_0 + seg_3 + seg_6 +
    med_group_final * seg_0 + med_group_final * seg_3 + med_group_final * seg_6 +
    (1 | person_id/subclass)
  
  # model
  model <- lmer(model_formula, data = data)

  print(summary(model))
  
  coef_summary <- summary(model)$coefficients
  conf_intervals <- confint(model, level = 0.95, method = "Wald")
  matching_rows <- intersect(rownames(conf_intervals), rownames(coef_summary))
  coef_df <- data.frame(
    Coefficient = matching_rows,
    Estimate = coef_summary[matching_rows, 1],
    `CI Lower` = conf_intervals[matching_rows, 1],
    `CI Upper` = conf_intervals[matching_rows, 2]
  )
 print(coef_df)
 
 # prediction
 new_data <- expand.grid(
  person_id = 1,
  subclass  = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1),
  med_group_final = levels(data$med_group_final),
  COVID_status = levels(data$COVID_status)
)

new_data <- new_data %>%
  mutate(
    seg_0 = pmax(0, pmin(relative_time, 3)) * (relative_time > 0),
    seg_3 = pmax(0, pmin(relative_time - 3, 3)) * (relative_time > 3),
    seg_6 = pmax(0, relative_time - 6)
  )

mf <- model@frame
new_data$med_group_final          <- factor(new_data$med_group_final, levels = levels(mf$med_group_final))
new_data$COVID_status <- factor(new_data$COVID_status, levels = levels(mf$COVID_status))
new_data <- dplyr::filter(new_data, !is.na(med_group_final), !is.na(COVID_status))
rhs <- reformulate(attr(terms(model), "term.labels"))

contr <- tryCatch(model@contrasts, error = function(e) NULL)
X <- model.matrix(rhs, new_data, contrasts.arg = contr)

b  <- lme4::fixef(model)
X <- X[, names(b), drop = FALSE]
new_data$fitted_values <- as.numeric(X %*% b)

Vb <- as.matrix(vcov(model))
R  <- chol((Vb + t(Vb))/2)
nsim <- 2000
Z <- matrix(rnorm(nsim * length(b)), nsim)
B <- sweep(Z %*% R, 2, b, `+`) 
pred_mat <- X %*% t(B)

#new_data$conf_low  <- apply(pred_mat, 1, quantile, 0.025)
#new_data$conf_high <- apply(pred_mat, 1, quantile, 0.975)

grp  <- interaction(new_data$med_group_final, new_data$relative_time, drop = TRUE)
gidx <- as.integer(grp)

gcounts <- tabulate(gidx, nbins = max(gidx))

pred_mat_avg <- rowsum(pred_mat, gidx, reorder = TRUE)
pred_mat_avg <- pred_mat_avg / gcounts

fitted_avg <- rowsum(new_data$fitted_values, gidx, reorder = TRUE) / gcounts
fitted_avg <- as.numeric(fitted_avg)

u <- vapply(sort(unique(gidx)), function(g) which(gidx == g)[1], integer(1))
key_df <- new_data[u, c("med_group_final", "relative_time")]

avg_data <- dplyr::tibble(
  med_group_final = key_df$med_group_final,
  relative_time   = key_df$relative_time,
  fitted_values   = fitted_avg,
  conf_low        = apply(pred_mat_avg, 1, quantile, 0.025),
  conf_high       = apply(pred_mat_avg, 1, quantile, 0.975)
) %>%
  dplyr::mutate(med_group_final = dplyr::recode(med_group_final,
    "met"  = "Metformin",
    "tir"  = "Tirzepatide",
    "sema" = "Semaglutide",
    "sglt" = "SGLT2"
  )) %>%
  dplyr::arrange(med_group_final, relative_time)

  p <- ggplot(avg_data, aes(x = relative_time, y = fitted_values, color = med_group_final)) +
    geom_line(size = 1.2) +
    geom_ribbon(aes(ymin = conf_low, ymax = conf_high, fill = med_group_final), alpha = 0.2, color = NA) +
    labs(
      x = "Time Relative to Drug Initiation (Months)",
      y = "Predicted Body Weight",
      color = "Medication Group",
      fill = "Medication Group",
      title = "Predicted Body Weight Over Time by Medication (Adjusted for COVID Status)"
    ) +
    scale_color_brewer(palette = "Dark2") +
    scale_fill_brewer(palette = "Dark2") +
    theme_minimal(base_size = 16) +
    theme(
      legend.position = "right",
      plot.title = element_text(size = 20, face = "bold"),
      axis.title = element_text(size = 18),
      axis.text = element_text(size = 14),
      legend.text = element_text(size = 14)
    )

  print(p)
  return(coef_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.fb2263f2-451c-4c18-b592-6d8e06ea5a85"),
    processed_data=Input(rid="ri.foundry.main.dataset.156d66b6-afaf-4016-b26c-954f83fe0f86")
)
Model_controlled_covid_multi_med_new_v0 <- function(processed_data) {
  library(dplyr)
  library(ggplot2)
  library(lme4)
  library(splines2)

  data <- processed_data

  # Save the boundary (range) of relative_time for consistent splines
  time_range <- range(data$relative_time, na.rm = TRUE)

  # Define spline term generator with fixed boundaries
  spline_terms <- function(x, knot, boundary) {
    s <- bSpline(x, knots = knot, degree = 1, Boundary.knots = boundary)
    colnames(s) <- paste0("spline_knot", knot, "_", seq_len(ncol(s)))
    return(s[, 1:2])  # Only use first two columns
  }

  # Build splines for the original data
  s0 <- spline_terms(data$relative_time, 0, boundary = time_range)
  s3 <- spline_terms(data$relative_time, 3, boundary = time_range)
  s6 <- spline_terms(data$relative_time, 6, boundary = time_range)
  data <- cbind(data, s0, s3, s6)
  spline_names <- c(colnames(s0), colnames(s3), colnames(s6))

  # Model formula
  model_formula <- as.formula(paste(
    "avg_weight ~ COVID_status + med_group_final * relative_time +",
    paste(spline_names, collapse = " + "),
    "+ (1 | person_id / subclass)"
  ))

  # Fit the model
  model <- lmer(model_formula, data = data)
  print(summary(model))

  # Coefficient summary
  coef_summary <- summary(model)$coefficients
  conf_intervals <- confint(model, level = 0.95, method = "Wald")

  coef_df <- data.frame(
    Coefficient = rownames(coef_summary),
    Estimate = coef_summary[, 1],
    `CI Lower` = conf_intervals[4:15, 1],
    `CI Upper` = conf_intervals[4:15, 2]
  )

  # Create new data for prediction
  new_data <- expand.grid(
    person_id = 1,
    subclass = unique(data$subclass)[1],
    relative_time = seq(-12, 12, by = 1),
    med_group_final = c("met", "tir", "sema", "sglt"),
    COVID_status = c("before_covid", "after_covid")
  ) %>%
    mutate(
      person_id = as.integer(factor(paste(med_group_final, COVID_status))),
      med_group_final = factor(med_group_final, levels = c("met", "tir", "sema", "sglt")),
      COVID_status = factor(COVID_status, levels = c("before_covid", "after_covid"))
    )

  # Build splines for new data (using same boundary)
  s0_new <- spline_terms(new_data$relative_time, 0, boundary = time_range)
  s3_new <- spline_terms(new_data$relative_time, 3, boundary = time_range)
  s6_new <- spline_terms(new_data$relative_time, 6, boundary = time_range)
  colnames(s0_new) <- colnames(s0)
  colnames(s3_new) <- colnames(s3)
  colnames(s6_new) <- colnames(s6)
  new_data <- cbind(new_data, s0_new, s3_new, s6_new)

  # Predict fitted values from fixed effects
  new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

  # Bootstrap CIs using bootMer
  set.seed(123)  # For reproducibility
  boot_results <- bootMer(
    model,
    FUN = function(fit) predict(fit, newdata = new_data, re.form = NA),
    nsim = 100,  # Number of bootstrap replicates
    use.u = FALSE,
    type = "parametric",
    parallel = "no"
  )

  boot_preds <- boot_results$t
  new_data$conf_low <- apply(boot_preds, 2, quantile, 0.025)
  new_data$conf_high <- apply(boot_preds, 2, quantile, 0.975)

  # Average across COVID status (if needed)
  avg_data <- new_data %>%
    group_by(relative_time, med_group_final) %>%
    summarize(
      fitted_values = mean(fitted_values),
      conf_low = mean(conf_low),
      conf_high = mean(conf_high),
      .groups = "drop"
    ) %>%
    mutate(med_group_final = recode(med_group_final,
      "met" = "Metformin",
      "tir" = "Tirzepatide",
      "sema" = "Semaglutide",
      "sglt" = "SGLT2"
    ))

  # Plot
  p <- ggplot(avg_data, aes(x = relative_time, y = fitted_values, color = med_group_final)) +
    geom_line(size = 1.2) +
    geom_ribbon(aes(ymin = conf_low, ymax = conf_high, fill = med_group_final), alpha = 0.2, color = NA) +
    labs(
      x = "Time Relative to Drug Initiation (Months)",
      y = "Predicted Body Weight",
      color = "Medication Group",
      fill = "Medication Group",
      title = "Predicted Body Weight Over Time by Medication (Adjusted for COVID Status)"
    ) +
    scale_color_brewer(palette = "Dark2") +
    scale_fill_brewer(palette = "Dark2") +
    theme_minimal(base_size = 16) +
    theme(
      legend.position = "right",
      plot.title = element_text(size = 20, face = "bold"),
      axis.title = element_text(size = 18),
      axis.text = element_text(size = 14),
      legend.text = element_text(size = 14)
    )

  print(p)
  return(coef_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.116b00fa-5dda-4e7b-a817-a55260b45b06"),
    processed_data=Input(rid="ri.foundry.main.dataset.156d66b6-afaf-4016-b26c-954f83fe0f86")
)
Non_responder_data <- function(processed_data) {

    library(dplyr)

  met = processed_data %>%
    filter(!is.na(earliest_metformin_date)) %>%
    mutate(
      start_date = as.Date(earliest_metformin_date),
      time_from_start = as.numeric(as.Date(date) - start_date)
    ) %>%
    group_by(person_id) %>%
    summarise(
      last_weight_before = max(avg_weight[time_from_start < 0], na.rm = TRUE),
      last_weight_within_year = max(avg_weight[time_from_start <= 365 & time_from_start >= 0], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(weight_change = (last_weight_within_year - last_weight_before)/last_weight_before*100) %>%
    mutate(non_responder = ifelse(weight_change >=-5, TRUE, FALSE)) %>%
    filter(non_responder)

  tir = processed_data %>%
    filter(!is.na(earliest_tirzepatide_date)) %>%
    mutate(
      start_date = as.Date(earliest_tirzepatide_date),
      time_from_start = as.numeric(as.Date(date) - start_date)
    ) %>%
    group_by(person_id) %>%
    summarise(
      last_weight_before = max(avg_weight[time_from_start < 0], na.rm = TRUE),
      last_weight_within_year = max(avg_weight[time_from_start <= 365 & time_from_start >= 0], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(weight_change = (last_weight_within_year - last_weight_before)/last_weight_before*100) %>%
    mutate(non_responder = ifelse(weight_change >= -5, TRUE, FALSE)) %>%
    filter(non_responder)

  sglt = processed_data %>%
    filter(!is.na(earliest_SGLT_2_date)) %>%
    mutate(
      start_date = as.Date(earliest_SGLT_2_date),
      time_from_start = as.numeric(as.Date(date) - start_date)
    ) %>%
    group_by(person_id) %>%
    summarise(
      last_weight_before = max(avg_weight[time_from_start < 0], na.rm = TRUE),
      last_weight_within_year = max(avg_weight[time_from_start <= 365 & time_from_start >= 0], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(weight_change = (last_weight_within_year - last_weight_before)/last_weight_before*100) %>%
    mutate(non_responder = ifelse(weight_change >= -5, TRUE, FALSE)) %>%
    filter(non_responder)

  sema = processed_data %>%
    filter(!is.na(earliest_semaglutide_date)) %>%
    mutate(
      start_date = as.Date(earliest_semaglutide_date),
      time_from_start = as.numeric(as.Date(date) - start_date)
    ) %>%
    group_by(person_id) %>%
    summarise(
      last_weight_before = max(avg_weight[time_from_start < 0], na.rm = TRUE),
      last_weight_within_year = max(avg_weight[time_from_start <= 365 & time_from_start >= 0], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(weight_change = (last_weight_within_year - last_weight_before)/last_weight_before*100) %>%
    mutate(non_responder = ifelse(weight_change >= -5, TRUE, FALSE)) %>%
    filter(non_responder)

 results <- rbind(met,tir,sglt,sema)

 return(results)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.00d4f203-f402-4e75-8960-dd5110faaa99"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
Sema_nr <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(tidyr)

selected_patients <- Height_weight_wide %>%
  filter(#(weight_before_metformin == 1 & weight_after_metformin == 1) |
        #(weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1) |
        (weight_before_semaglutide == 1 & weight_after_semaglutide == 1) #|
        #(weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1)
        ) %>%
  mutate(med = "sema") 

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") 

return(df)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.6894d2a2-73a4-4da6-8c4d-d388e8286cce"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
Sglt_nr <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(tidyr)

selected_patients <- Height_weight_wide %>%
  filter(#(weight_before_metformin == 1 & weight_after_metformin == 1) |
        #(weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1) |
        #(weight_before_semaglutide == 1 & weight_after_semaglutide == 1) #|
        (weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1)
        ) %>%
  mutate(med = "sglt")

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id")
return(df)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.975b4ecb-7fc3-469e-ac33-a56f3315bdb7"),
    Data_responder_predict_flag=Input(rid="ri.foundry.main.dataset.a3734361-bdc4-4749-b3fa-3327e5eedf62")
)
Tabel1_nonrespond <- function(Data_responder_predict_flag) {
    library(dplyr)
    table1 <- Data_responder_predict_flag %>% 
    group_by(med) %>% 
    summarize(
        non_respond = n() - sum(month12_responder),
        non_respond_percent = round(non_respond/n()*100,1)
    )
    return(table1)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.1b428422-d263-40f5-93b2-521ab461db97"),
    Wide_main_dataset_dia=Input(rid="ri.foundry.main.dataset.deb4f794-8bdf-4aff-a894-96e8efe2dac7")
)
Table1_diabetes <- function(Wide_main_dataset_dia) {
     library(dplyr)
 variables = c("type1","type2")
 medication_groups <- c("Overall", "Tirzepatide", "Semaglutide", "Metformin", "SGLT2")

 empty_table1 <- data.frame(
    Variable = variables,
    matrix(NA, nrow = length(variables), ncol = length(medication_groups))
  )

 med_groups <- list(
  Tirzepatide = (Wide_main_dataset_dia$weight_before_tirzepatide == 1 & Wide_main_dataset_dia$weight_after_tirzepatide == 1),
  Semaglutide = (Wide_main_dataset_dia$weight_before_semaglutide == 1 & Wide_main_dataset_dia$weight_after_semaglutide == 1),
  Metformin   = (Wide_main_dataset_dia$weight_before_metformin == 1 & Wide_main_dataset_dia$weight_after_metformin == 1),
  SGLT2       = (Wide_main_dataset_dia$weight_before_SGLT_2 == 1 & Wide_main_dataset_dia$weight_after_SGLT_2 == 1)
)

  count_type <- function(df, filter, type) {
    df %>%
      filter(!!filter, DIA == type) %>%
      distinct(person_id) %>%
      nrow()
  }

  type1_counts <- sapply(med_groups, function(flt) count_type(Wide_main_dataset_dia, flt, 1))
  type2_counts <- sapply(med_groups, function(flt) count_type(Wide_main_dataset_dia, flt, 2))

total_counts <- sapply(med_groups, function(flt) {
    Wide_main_dataset_dia %>%
      filter(!!flt) %>%
      distinct(person_id) %>%
      nrow()
  })

  type1_percentages <- round(100 * type1_counts / total_counts, 1)
  type2_percentages <- round(100 * type2_counts / total_counts, 1)

  empty_table1[1, 3:6] <- paste0(type1_counts, " (", type1_percentages, "%)")
  empty_table1[2, 3:6] <- paste0(type2_counts, " (", type2_percentages, "%)")
 total_n_overall <- Wide_main_dataset_dia %>%
    distinct(person_id) %>%
    nrow()

  type1_overall <- Wide_main_dataset_dia %>%
    filter(DIA == 1) %>%
    distinct(person_id) %>%
    nrow()

  type2_overall <- Wide_main_dataset_dia %>%
    filter(DIA == 2) %>%
    distinct(person_id) %>%
    nrow()

  empty_table1[1, 2] <- paste0(type1_overall, " (", round(100 * type1_overall / total_n_overall, 1), "%)")
  empty_table1[2, 2] <- paste0(type2_overall, " (", round(100 * type2_overall / total_n_overall, 1), "%)")

  return(empty_table1)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.9abfb9fb-b17c-4611-91f8-49e9fc377b3e"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
Tir_nr <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(tidyr)

selected_patients <- Height_weight_wide %>%
  filter(#(weight_before_metformin == 1 & weight_after_metformin == 1) #|
        (weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1) #|
        #(weight_before_semaglutide == 1 & weight_after_semaglutide == 1) |
        #(weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1)
        ) %>%
  mutate(med = "tir")

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id")
  
return(df)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.d7ac0bfe-92f5-4167-a66f-035143df62d6"),
    Weight_COVID=Input(rid="ri.foundry.main.dataset.ddb37185-0fc9-4b40-8cfb-025d036dd2e0")
)
Weight_covid_summary <- function(Weight_COVID) {
    library(dplyr)
    library(tidyr)
    
summarize_weight_data <- function(weight_df) {
  weight_summary <- weight_df %>%
    rowwise() %>%
    mutate(
      num_drugs = sum(
        weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1,
        weight_before_semaglutide == 1 & weight_after_semaglutide == 1,
        weight_before_metformin == 1 & weight_after_metformin == 1,
        weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1
      )
    ) %>%
    ungroup() %>%
    summarise(
      # Total number of patients with weight data before and after drug initiation
      tirzepatide = sum(weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1, na.rm = TRUE),
      semaglutide = sum(weight_before_semaglutide == 1 & weight_after_semaglutide == 1, na.rm = TRUE),
      metformin = sum(weight_before_metformin == 1 & weight_after_metformin == 1, na.rm = TRUE),
      SGLT_2 = sum(weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1, na.rm = TRUE),
      multiple_drugs = sum(num_drugs > 1, na.rm = TRUE),  # Count patients with >1 drugs

      # COVID-related breakdown
      tirzepatide_before_covid = sum(weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1 & tirzepatide_vs_covid == "Before", na.rm = TRUE),
      tirzepatide_after_covid = sum(weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1 & tirzepatide_vs_covid == "After", na.rm = TRUE),

      semaglutide_before_covid = sum(weight_before_semaglutide == 1 & weight_after_semaglutide == 1 & semaglutide_vs_covid == "Before", na.rm = TRUE),
      semaglutide_after_covid = sum(weight_before_semaglutide == 1 & weight_after_semaglutide == 1 & semaglutide_vs_covid == "After", na.rm = TRUE),

      metformin_before_covid = sum(weight_before_metformin == 1 & weight_after_metformin == 1 & metformin_vs_covid == "Before", na.rm = TRUE),
      metformin_after_covid = sum(weight_before_metformin == 1 & weight_after_metformin == 1 & metformin_vs_covid == "After", na.rm = TRUE),

      SGLT_2_before_covid = sum(weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1 & SGLT_2_vs_covid == "Before", na.rm = TRUE),
      SGLT_2_after_covid = sum(weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1 & SGLT_2_vs_covid == "After", na.rm = TRUE),

      multiple_drugs_before_covid = sum(num_drugs > 1 & (
        tirzepatide_vs_covid == "Before" | 
        semaglutide_vs_covid == "Before" | 
        metformin_vs_covid == "Before" | 
        SGLT_2_vs_covid == "Before"), na.rm = TRUE),
      
      multiple_drugs_after_covid = sum(num_drugs > 1 & (
        tirzepatide_vs_covid == "After" | 
        semaglutide_vs_covid == "After" | 
        metformin_vs_covid == "After" | 
        SGLT_2_vs_covid == "After"), na.rm = TRUE)
    ) %>%
    pivot_longer(cols = everything(), names_to = "category", values_to = "count")

  return(weight_summary)
}

weight_covid_summary<-summarize_weight_data(Weight_COVID)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.35be6229-ebdd-4490-bcdf-124ffa0976ef"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04")
)
Weight_summary <- function(Height_weight_wide) {
 library(dplyr)

 library(dplyr)

summarize_weight_data <- function(weight_df) {
  weight_summary <- weight_df %>%
    rowwise() %>%
    mutate(
      num_drugs = sum(
        weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1,
        weight_before_semaglutide == 1 & weight_after_semaglutide == 1,
        weight_before_metformin == 1 & weight_after_metformin == 1,
        weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1
      )
    ) %>%
    ungroup() %>%
    summarise(
      tirzepatide = sum(weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1, na.rm = TRUE),
      semaglutide = sum(weight_before_semaglutide == 1 & weight_after_semaglutide == 1, na.rm = TRUE),
      metformin = sum(weight_before_metformin == 1 & weight_after_metformin == 1, na.rm = TRUE),
      SGLT_2 = sum(weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1, na.rm = TRUE),
      multiple_drugs = sum(num_drugs > 1, na.rm = TRUE)  # Count patients with >1 drugs
    )

  return(weight_summary)
}

weight_summary <- summarize_weight_data(Height_weight_wide)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.deb4f794-8bdf-4aff-a894-96e8efe2dac7"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30"),
    long_med_dia=Input(rid="ri.foundry.main.dataset.dc8e5bc5-e9c0-4d20-918e-4cf8e3f5da9d")
)
Wide_main_dataset_dia <- function(Wide_main_dataset, long_med_dia, Height_weight_wide) {
    library(dplyr)
    
   selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1)|
        (weight_before_semaglutide == 1 & weight_after_semaglutide == 1) |
        (weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1))

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id")

   new_data <- df %>%
    left_join(long_med_dia, by = "person_id")

    return(new_data)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.8967fde8-2b27-40c0-8019-7d81ea11a0ee"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30"),
    long_med_nd=Input(rid="ri.foundry.main.dataset.914243b8-757a-45cd-9e42-5399e346b171")
)
Wide_main_dataset_nondiabete <- function(Wide_main_dataset, long_med_nd) {
    library(dplyr)
    new_data <- Wide_main_dataset %>% filter(person_id%in% long_med_nd$person_id)
    return(new_data)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.e613c816-038c-4d3d-9f6f-f705d5c36846"),
    prop_score_sema_met=Input(rid="ri.foundry.main.dataset.11725f3e-7071-480a-a411-021393af2a3b"),
    prop_score_sglt_met=Input(rid="ri.foundry.main.dataset.d524dcb1-12ab-4d22-a7da-c8071eb3a3cc"),
    prop_score_tir_met=Input(rid="ri.foundry.main.dataset.83520088-767b-4dd5-9c68-7a25113c692f")
)
dat_full <- function(prop_score_tir_met, prop_score_sema_met, prop_score_sglt_met) {

    library (lubridate)

        # Add prefixes to the 'subclass' column in each data frame
    prop_score_tir_met$subclass <- paste0("A", prop_score_tir_met$subclass)
    prop_score_tir_met$med_group <- "tir"
    prop_score_sema_met$subclass <- paste0("B", prop_score_sema_met$subclass)
    prop_score_sema_met$med_group <- "sema"
    prop_score_sglt_met$subclass <- paste0("C", prop_score_sglt_met$subclass)
    prop_score_sglt_met$med_group <- "sglt"

    df1 = prop_score_tir_met
    df2 = prop_score_sema_met 
    df3 = prop_score_sglt_met

    # Step 1: Find all unique column names across the datasets
    all_columns <- union(union(colnames(df1), colnames(df2)), colnames(df3))

# Step 2: Add missing columns to each dataset with NA values
    df1[setdiff(all_columns, colnames(df1))] <- NA
    df2[setdiff(all_columns, colnames(df2))] <- NA
    df3[setdiff(all_columns, colnames(df3))] <- NA

    # Step 3: Reorder columns to match across datasets
    df1 <- df1[, all_columns]
    df2 <- df2[, all_columns]
    df3 <- df3[, all_columns]

    df1$earliest_SGLT_2_date = as.Date (df1$earliest_SGLT_2_date)
    df2$earliest_SGLT_2_date = as.Date (df2$earliest_SGLT_2_date)
    df3$earliest_SGLT_2_date = as.Date (df3$earliest_SGLT_2_date)

    df1$earliest_tirzepatide_date = as.Date (df1$earliest_tirzepatide_date)
    df2$earliest_tirzepatide_date = as.Date (df2$earliest_tirzepatide_date)
    df3$earliest_tirzepatide_date = as.Date (df3$earliest_tirzepatide_date)

    df1$earliest_semaglutide_date = as.Date (df1$earliest_semaglutide_date)
    df2$earliest_semaglutide_date = as.Date (df2$earliest_semaglutide_date)
    df3$earliest_semaglutide_date = as.Date (df3$earliest_semaglutide_date)

    df_male_full = rbind(df1, df2, df3)

    return (df_male_full)
    
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.a7884fbf-5f05-45b3-a6ed-3546455a8d59"),
    Medication_long=Input(rid="ri.foundry.main.dataset.0ef15a9d-c6fa-47b5-b065-c6cab3c0f84f")
)
long_nd <- function(Medication_long) {
    library(dplyr)

 person_ids_only_zero_DIA <- Medication_long %>%
  group_by(person_id) %>%
  summarise(all_zero = all(DIA == 0, na.rm = TRUE)) %>%
  filter(all_zero) %>% 
  select(person_id)

 return(person_ids_only_zero_DIA) 

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.ca460653-417c-42e3-a7bc-8015119de15b"),
    Met_nr=Input(rid="ri.foundry.main.dataset.6af625ca-599c-436b-91b7-7341bbbc6a49"),
    met_joined_data=Input(rid="ri.foundry.main.dataset.024846c4-49d2-42f6-aba3-795945adce7b")
)
met_responder_flag <- function(Met_nr, met_joined_data) {
  library(dplyr)
  library(tidyr)
  
  joined <- met_joined_data
  med_data <- Met_nr %>% mutate(start_date = earliest_metformin_date)

  compute_response <- function(df, months) {
    target_day <- months * 30.44
    response_df <- df %>%
      filter(between(days_from_start, -365, 365)) %>%
      group_by(person_id) %>%
      summarise(
        before_weight = avg_weight[which.max(date[days_from_start <= 0])],
        after_weight = avg_weight[which.min(abs(days_from_start - target_day))],
        .groups = "drop"
      ) %>%
      mutate(
        !!paste0("month", months, "_responder") := (after_weight - before_weight)/before_weight * 100 <= -5
      ) %>%
      select(person_id, ends_with("_responder"))
    
    return(response_df)
  }

  responses <- list(
    compute_response(joined, 3),
    compute_response(joined, 6),
    compute_response(joined, 12)
  )

  full_flags <- Reduce(function(x, y) full_join(x, y, by = "person_id"), responses)

  return(med_data %>% left_join(full_flags, by = "person_id"))
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.2c428cb5-277b-460b-b140-c769784a68a3"),
    met_responder_predict_flag=Input(rid="ri.foundry.main.dataset.b268c46e-cf26-4d49-a0a6-1b07cd396247")
)
met_responder_model12 <- function(met_responder_predict_flag) {
  library(tidyr)
  library(dplyr)
  library(forcats)
  
  met_responder_predict_flag <- met_responder_predict_flag %>%
    mutate(month12_nonresponder = ifelse(month12_responder == TRUE, 0, 1)) %>% 
    filter(sex %in% c("FEMALE", "MALE"), race_ethnicity !="Unknown") %>% 
    mutate(
        race_ethnicity = fct_relevel(race_ethnicity, "White Non-Hispanic"),
        CCI_cat = case_when(
            MAX_CCI >=1 & MAX_CCI <=2 ~ '1-2', 
            MAX_CCI >=3 & MAX_CCI <=5 ~ '3-5', 
            MAX_CCI > 5 ~ '>5',
            TRUE ~ '0'
        )
    ) %>% 
    mutate(
        CCI_cat = fct_relevel(CCI_cat, "0")
    )
  
  model <- glm(
    month12_nonresponder ~ sex + current_age + race_ethnicity + CCI_cat + ANY_HIV,
    data = met_responder_predict_flag,
    family = binomial(link = "logit")
  )
  
  or <- exp(coef(model))
  ci <- exp(confint(model))
  print(or)
  print(ci)
  odds_ratio_df <- data.frame(
    term = names(or),
    OR = round(or, 3),
    CI_lower = round(ci[, 1], 3),
    CI_upper = round(ci[, 2], 3),
    row.names = NULL
  )
  
  return(odds_ratio_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.8ee6c3ce-9d51-4f97-a8b5-24cfd220ddde"),
    met_responder_predict_flag=Input(rid="ri.foundry.main.dataset.b268c46e-cf26-4d49-a0a6-1b07cd396247")
)
met_responder_model3 <- function(met_responder_predict_flag) {
  library(tidyr)
  library(dplyr)
  library(forcats)
  
  met_responder_predict_flag <- met_responder_predict_flag %>%
    mutate(month3_nonresponder = ifelse(month3_responder == TRUE, 0, 1)) %>% 
    filter(sex %in% c("FEMALE", "MALE"), race_ethnicity !="Unknown") %>% 
    mutate(
        race_ethnicity = fct_relevel(race_ethnicity, "White Non-Hispanic"),
        CCI_cat = case_when(
            MAX_CCI >=1 & MAX_CCI <=2 ~ '1-2', 
            MAX_CCI >=3 & MAX_CCI <=5 ~ '3-5', 
            MAX_CCI > 5 ~ '>5',
            TRUE ~ '0'
        )
    ) %>% 
    mutate(
        CCI_cat = fct_relevel(CCI_cat, "0")
    )
  
  model <- glm(
    month3_nonresponder ~ sex + current_age + race_ethnicity + CCI_cat + ANY_HIV,
    data = met_responder_predict_flag,
    family = binomial(link = "logit")
  )
  
  or <- exp(coef(model))
  ci <- exp(confint(model))
  print(or)
  print(ci)
  odds_ratio_df <- data.frame(
    term = names(or),
    OR = round(or, 3),
    CI_lower = round(ci[, 1], 3),
    CI_upper = round(ci[, 2], 3),
    row.names = NULL
  )
  
  return(odds_ratio_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.f2d511f3-c519-469a-bcaa-2ead4236ddaf"),
    met_responder_predict_flag=Input(rid="ri.foundry.main.dataset.b268c46e-cf26-4d49-a0a6-1b07cd396247")
)
met_responder_model6 <- function(met_responder_predict_flag) {
  library(tidyr)
  library(dplyr)
  library(forcats)
  
  met_responder_predict_flag <- met_responder_predict_flag %>%
    mutate(month6_nonresponder = ifelse(month6_responder == TRUE, 0, 1)) %>% 
    filter(sex %in% c("FEMALE", "MALE"), race_ethnicity !="Unknown") %>% 
    mutate(
        race_ethnicity = fct_relevel(race_ethnicity, "White Non-Hispanic"),
        CCI_cat = case_when(
            MAX_CCI >=1 & MAX_CCI <=2 ~ '1-2', 
            MAX_CCI >=3 & MAX_CCI <=5 ~ '3-5', 
            MAX_CCI > 5 ~ '>5',
            TRUE ~ '0'
        )
    ) %>% 
    mutate(
        CCI_cat = fct_relevel(CCI_cat, "0")
    )
  
  model <- glm(
    month6_nonresponder ~ sex + current_age + race_ethnicity + CCI_cat + ANY_HIV,
    data = met_responder_predict_flag,
    family = binomial(link = "logit")
  )
  
  or <- exp(coef(model))
  ci <- exp(confint(model))
  print(or)
  print(ci)
  odds_ratio_df <- data.frame(
    term = names(or),
    OR = round(or, 3),
    CI_lower = round(ci[, 1], 3),
    CI_upper = round(ci[, 2], 3),
    row.names = NULL
  )
  
  return(odds_ratio_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.b268c46e-cf26-4d49-a0a6-1b07cd396247"),
    Met_nr=Input(rid="ri.foundry.main.dataset.6af625ca-599c-436b-91b7-7341bbbc6a49"),
    met_joined_data=Input(rid="ri.foundry.main.dataset.024846c4-49d2-42f6-aba3-795945adce7b")
)
met_responder_predict_flag <- function(Met_nr, met_joined_data) {
  library(dplyr)
  library(tidyr)

  joined <- met_joined_data
  med_data <- Met_nr %>% mutate(start_date = earliest_metformin_date)

  compute_response_window <- function(df, months) {
    max_day <- months * 30.44
    df %>%
      filter(days_from_start >= 0, days_from_start <= max_day) %>%
      group_by(person_id) %>%
      summarise(
        min_weight = min(avg_weight[days_from_start <= max_day], na.rm = TRUE),
        last_weight = avg_weight[which.min(abs(days_from_start - 0))],
        .groups = "drop"
      ) %>%
      mutate(
        !!paste0("month", months, "_responder") :=
          (last_weight - min_weight) / last_weight >= 0.05
      ) %>%
      select(person_id, ends_with("_responder"))
  }

  responses <- list(
    compute_response_window(joined, 3),
    compute_response_window(joined, 6),
    compute_response_window(joined, 12)
  )

  full_flags <- Reduce(function(x, y) full_join(x, y, by = "person_id"), responses)

  result <- med_data %>% left_join(full_flags, by = "person_id")
  return(result)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.bf783cb5-6a65-445a-bce8-c38eb46e29d6"),
    processed_data_nd=Input(rid="ri.foundry.main.dataset.34ffb7a2-e2d8-4ef7-a549-58e900fb90f9")
)
model_controlled_covid_multi_med_new_nd <- function(processed_data_nd) {
  library(dplyr)
  library(ggplot2)
  library(lme4)
  library(splines2)

  data <- processed_data_nd
  
  data <- data %>%
  mutate(
    med_group_final = factor(med_group_final, levels = c("met", "tir", "sema", "sglt")),
    COVID_status = factor(COVID_status, levels = c("before_covid", "after_covid"))
  )
  
  time_range <- range(data$relative_time, na.rm = TRUE)

  #spline_terms <- function(x, knot, boundary) {
  #  s <- bSpline(x, knots = knot, degree = 1, Boundary.knots = boundary)
  #  colnames(s) <- paste0("spline_knot", knot, "_", seq_len(ncol(s)))
  #  return(s[, 1:2]) 
  #}

  #s0 <- spline_terms(data$relative_time, 0, boundary = time_range)
  #s3 <- spline_terms(data$relative_time, 3, boundary = time_range)
  #s6 <- spline_terms(data$relative_time, 6, boundary = time_range)
  #data <- cbind(data, s0, s3, s6)
  #spline_names <- c(colnames(s0), colnames(s3), colnames(s6))

  #model_formula <- as.formula(paste(
  #  "avg_weight ~ COVID_status + med_group_final_final * relative_time +",
  #  paste(spline_names, collapse = " + "),
  #  "+ (1 | person_id / subclass)"
  #))

  data <- data %>%
    mutate(
      seg_0 = pmax(0, pmin(relative_time, 3)) * (relative_time > 0),  
      seg_3 = pmax(0, pmin(relative_time - 3, 3)) * (relative_time > 3), 
      seg_6 = pmax(0, relative_time - 6)
    )
  
  model_formula <- avg_weight ~ COVID_status + relative_time + med_group_final +
    seg_0 + seg_3 + seg_6 +
    med_group_final * seg_0 + med_group_final * seg_3 + med_group_final * seg_6 +
    (1 | person_id/subclass)
  
  model <- lmer(model_formula, data = data)

  print(summary(model))
  
  coef_summary <- summary(model)$coefficients
  conf_intervals <- confint(model, level = 0.95, method = "Wald")
  matching_rows <- intersect(rownames(conf_intervals), rownames(coef_summary))
  coef_df <- data.frame(
    Coefficient = matching_rows,
    Estimate = coef_summary[matching_rows, 1],
    `CI Lower` = conf_intervals[matching_rows, 1],
    `CI Upper` = conf_intervals[matching_rows, 2]
  )
 
 new_data <- expand.grid(
  person_id = 1,
  subclass  = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1),
  med_group_final = levels(data$med_group_final),
  COVID_status = levels(data$COVID_status)
)

 new_data <- new_data %>%
  mutate(
    seg_0 = pmax(0, pmin(relative_time, 3)) * (relative_time > 0),
    seg_3 = pmax(0, pmin(relative_time - 3, 3)) * (relative_time > 3),
    seg_6 = pmax(0, relative_time - 6)
  )

 new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

  #s0_new <- spline_terms(new_data$relative_time, 0, boundary = time_range)
  #s3_new <- spline_terms(new_data$relative_time, 3, boundary = time_range)
  #s6_new <- spline_terms(new_data$relative_time, 6, boundary = time_range)
  #colnames(s0_new) <- colnames(s0)
  #colnames(s3_new) <- colnames(s3)
  #colnames(s6_new) <- colnames(s6)
  #new_data <- cbind(new_data, s0_new, s3_new, s6_new)

  #new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

 
set.seed(123)
 boot_results <- bootMer(
  model,
  FUN = function(fit) predict(fit, newdata = new_data, re.form = NA),
  nsim = 100,
  use.u = FALSE,
  type = "parametric",
  parallel = "no"
)

boot_mat <- boot_results$t
new_data$conf_low  <- apply(boot_mat, 2, quantile, 0.025)
new_data$conf_high <- apply(boot_mat, 2, quantile, 0.975)

avg_data <- new_data %>%
  group_by(relative_time, med_group_final, COVID_status) %>%
  summarize(
    fitted_values = mean(fitted_values),
    conf_low  = mean(conf_low),
    conf_high = mean(conf_high),
    .groups = "drop"
  ) %>%
  mutate(med_group_final = recode(med_group_final,
    "met"  = "Metformin",
    "tir"  = "Tirzepatide",
    "sema" = "Semaglutide",
    "sglt" = "SGLT2"
  ))

  p <- ggplot(avg_data, aes(x = relative_time, y = fitted_values, color = med_group_final)) +
    geom_line(size = 1.2) +
    geom_ribbon(aes(ymin = conf_low, ymax = conf_high, fill = med_group_final), alpha = 0.2, color = NA) +
    labs(
      x = "Time Relative to Drug Initiation (Months)",
      y = "Predicted Body Weight",
      color = "Medication Group",
      fill = "Medication Group",
      title = "Predicted Body Weight Over Time by Medication (Adjusted for COVID Status)"
    ) +
    scale_color_brewer(palette = "Dark2") +
    scale_fill_brewer(palette = "Dark2") +
    theme_minimal(base_size = 16) +
    theme(
      legend.position = "right",
      plot.title = element_text(size = 20, face = "bold"),
      axis.title = element_text(size = 18),
      axis.text = element_text(size = 14),
      legend.text = element_text(size = 14)
    )

  print(p)
  return(coef_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.29d23353-ebf1-4c85-8c8a-1e50de3c3975"),
    processed_data_nd=Input(rid="ri.foundry.main.dataset.34ffb7a2-e2d8-4ef7-a549-58e900fb90f9")
)
model_controlled_covid_multi_med_new_nd2 <- function(processed_data_nd) {
  library(dplyr)
  library(ggplot2)
  library(lme4)
  library(splines2)
  library(mvtnorm)

  data <- processed_data_nd
  
  data <- data %>%
  mutate(
    med_group_final = factor(med_group_final, levels = c("met", "tir", "sema", "sglt")),
    COVID_status = factor(COVID_status, levels = c("before_covid", "after_covid"))
  )
  
  time_range <- range(data$relative_time, na.rm = TRUE)

  #spline_terms <- function(x, knot, boundary) {
  #  s <- bSpline(x, knots = knot, degree = 1, Boundary.knots = boundary)
  #  colnames(s) <- paste0("spline_knot", knot, "_", seq_len(ncol(s)))
  #  return(s[, 1:2]) 
  #}

  #s0 <- spline_terms(data$relative_time, 0, boundary = time_range)
  #s3 <- spline_terms(data$relative_time, 3, boundary = time_range)
  #s6 <- spline_terms(data$relative_time, 6, boundary = time_range)
  #data <- cbind(data, s0, s3, s6)
  #spline_names <- c(colnames(s0), colnames(s3), colnames(s6))

  #model_formula <- as.formula(paste(
  #  "avg_weight ~ COVID_status + med_group_final_final * relative_time +",
  #  paste(spline_names, collapse = " + "),
  #  "+ (1 | person_id / subclass)"
  #))

  data <- data %>%
    mutate(
      seg_0 = pmax(0, pmin(relative_time, 3)) * (relative_time > 0),  
      seg_3 = pmax(0, pmin(relative_time - 3, 3)) * (relative_time > 3), 
      seg_6 = pmax(0, relative_time - 6)
    )
  
  model_formula <- avg_weight ~ COVID_status + relative_time + med_group_final +
    seg_0 + seg_3 + seg_6 +
    med_group_final * seg_0 + med_group_final * seg_3 + med_group_final * seg_6 +
    (1 | person_id/subclass)
  
  # model
  model <- lmer(model_formula, data = data)

  print(summary(model))
  
  coef_summary <- summary(model)$coefficients
  conf_intervals <- confint(model, level = 0.95, method = "Wald")
  matching_rows <- intersect(rownames(conf_intervals), rownames(coef_summary))
  coef_df <- data.frame(
    Coefficient = matching_rows,
    Estimate = coef_summary[matching_rows, 1],
    `CI Lower` = conf_intervals[matching_rows, 1],
    `CI Upper` = conf_intervals[matching_rows, 2]
  )
 print(coef_df)
 
 # prediction
 new_data <- expand.grid(
  person_id = 1,
  subclass  = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1),
  med_group_final = levels(data$med_group_final),
  COVID_status = levels(data$COVID_status)
)

new_data <- new_data %>%
  mutate(
    seg_0 = pmax(0, pmin(relative_time, 3)) * (relative_time > 0),
    seg_3 = pmax(0, pmin(relative_time - 3, 3)) * (relative_time > 3),
    seg_6 = pmax(0, relative_time - 6)
  )

mf <- model@frame
new_data$med_group_final          <- factor(new_data$med_group_final, levels = levels(mf$med_group_final))
new_data$COVID_status <- factor(new_data$COVID_status, levels = levels(mf$COVID_status))
new_data <- dplyr::filter(new_data, !is.na(med_group_final), !is.na(COVID_status))
rhs <- reformulate(attr(terms(model), "term.labels"))

contr <- tryCatch(model@contrasts, error = function(e) NULL)
X <- model.matrix(rhs, new_data, contrasts.arg = contr)

b  <- lme4::fixef(model)
X <- X[, names(b), drop = FALSE]
new_data$fitted_values <- as.numeric(X %*% b)

Vb <- as.matrix(vcov(model))
R  <- chol((Vb + t(Vb))/2)
nsim <- 2000
Z <- matrix(rnorm(nsim * length(b)), nsim)
B <- sweep(Z %*% R, 2, b, `+`) 
pred_mat <- X %*% t(B)

#new_data$conf_low  <- apply(pred_mat, 1, quantile, 0.025)
#new_data$conf_high <- apply(pred_mat, 1, quantile, 0.975)

grp  <- interaction(new_data$med_group_final, new_data$relative_time, drop = TRUE)
gidx <- as.integer(grp)

gcounts <- tabulate(gidx, nbins = max(gidx))

pred_mat_avg <- rowsum(pred_mat, gidx, reorder = TRUE)
pred_mat_avg <- pred_mat_avg / gcounts

fitted_avg <- rowsum(new_data$fitted_values, gidx, reorder = TRUE) / gcounts
fitted_avg <- as.numeric(fitted_avg)

u <- vapply(sort(unique(gidx)), function(g) which(gidx == g)[1], integer(1))
key_df <- new_data[u, c("med_group_final", "relative_time")]

avg_data <- dplyr::tibble(
  med_group_final = key_df$med_group_final,
  relative_time   = key_df$relative_time,
  fitted_values   = fitted_avg,
  conf_low        = apply(pred_mat_avg, 1, quantile, 0.025),
  conf_high       = apply(pred_mat_avg, 1, quantile, 0.975)
) %>%
  dplyr::mutate(med_group_final = dplyr::recode(med_group_final,
    "met"  = "Metformin",
    "tir"  = "Tirzepatide",
    "sema" = "Semaglutide",
    "sglt" = "SGLT2"
  )) %>%
  dplyr::arrange(med_group_final, relative_time)

  p <- ggplot(avg_data, aes(x = relative_time, y = fitted_values, color = med_group_final)) +
    geom_line(size = 1.2) +
    geom_ribbon(aes(ymin = conf_low, ymax = conf_high, fill = med_group_final), alpha = 0.2, color = NA) +
    labs(
      x = "Time Relative to Drug Initiation (Months)",
      y = "Predicted Body Weight",
      color = "Medication Group",
      fill = "Medication Group",
      title = "Predicted Body Weight Over Time by Medication (Adjusted for COVID Status)"
    ) +
    scale_color_brewer(palette = "Dark2") +
    scale_fill_brewer(palette = "Dark2") +
    theme_minimal(base_size = 16) +
    theme(
      legend.position = "right",
      plot.title = element_text(size = 20, face = "bold"),
      axis.title = element_text(size = 18),
      axis.text = element_text(size = 14),
      legend.text = element_text(size = 14)
    )

  print(p)
  return(coef_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.c7c2640e-ccf5-4718-9679-5cc5d7f91719"),
    processed_data=Input(rid="ri.foundry.main.dataset.156d66b6-afaf-4016-b26c-954f83fe0f86")
)
model_multi_med_after_covid <- function(processed_data) {
  library(dplyr)
  library(ggplot2)
  library(lme4)
  library(splines2)
  library(mvtnorm)
  
  data <- processed_data %>% 
  filter(COVID_status == 'after_covid') %>% 
  mutate(
    med_group_final = factor(med_group_final, levels = c("met", "tir", "sema", "sglt"))
  )
  
  time_range <- range(data$relative_time, na.rm = TRUE)

  #spline_terms <- function(x, knot, boundary) {
  #  s <- bSpline(x, knots = knot, degree = 1, Boundary.knots = boundary)
  #  colnames(s) <- paste0("spline_knot", knot, "_", seq_len(ncol(s)))
  #  return(s[, 1:2]) 
  #}

  #s0 <- spline_terms(data$relative_time, 0, boundary = time_range)
  #s3 <- spline_terms(data$relative_time, 3, boundary = time_range)
  #s6 <- spline_terms(data$relative_time, 6, boundary = time_range)
  #data <- cbind(data, s0, s3, s6)
  #spline_names <- c(colnames(s0), colnames(s3), colnames(s6))

  #model_formula <- as.formula(paste(
  #  "avg_weight ~ COVID_status + med_group_final_final * relative_time +",
  #  paste(spline_names, collapse = " + "),
  #  "+ (1 | person_id / subclass)"
  #))

  data <- data %>%
    mutate(
      seg_0 = pmax(0, pmin(relative_time, 3)) * (relative_time > 0),  
      seg_3 = pmax(0, pmin(relative_time - 3, 3)) * (relative_time > 3), 
      seg_6 = pmax(0, relative_time - 6)
    )
  
  model_formula <- avg_weight ~  relative_time + med_group_final +
    seg_0 + seg_3 + seg_6 +
    med_group_final * seg_0 + med_group_final * seg_3 + med_group_final * seg_6 +
    (1 | person_id/subclass)
  
  # model
  model <- lmer(model_formula, data = data)

  print(summary(model))
  
  coef_summary <- summary(model)$coefficients
  conf_intervals <- confint(model, level = 0.95, method = "Wald")
  matching_rows <- intersect(rownames(conf_intervals), rownames(coef_summary))
  coef_df <- data.frame(
    Coefficient = matching_rows,
    Estimate = coef_summary[matching_rows, 1],
    `CI Lower` = conf_intervals[matching_rows, 1],
    `CI Upper` = conf_intervals[matching_rows, 2]
  )
 print(coef_df)
 
 # prediction
 new_data <- expand.grid(
  person_id = 1,
  subclass  = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1),
  med_group_final = levels(data$med_group_final)
)

new_data <- new_data %>%
  mutate(
    seg_0 = pmax(0, pmin(relative_time, 3)) * (relative_time > 0),
    seg_3 = pmax(0, pmin(relative_time - 3, 3)) * (relative_time > 3),
    seg_6 = pmax(0, relative_time - 6)
  )

mf <- model@frame
new_data$med_group_final          <- factor(new_data$med_group_final, levels = levels(mf$med_group_final))
new_data <- dplyr::filter(new_data, !is.na(med_group_final))
rhs <- reformulate(attr(terms(model), "term.labels"))

contr <- tryCatch(model@contrasts, error = function(e) NULL)
X <- model.matrix(rhs, new_data, contrasts.arg = contr)

b  <- lme4::fixef(model)
X <- X[, names(b), drop = FALSE]
new_data$fitted_values <- as.numeric(X %*% b)

Vb <- as.matrix(vcov(model))
R  <- chol((Vb + t(Vb))/2)
nsim <- 2000
Z <- matrix(rnorm(nsim * length(b)), nsim)
B <- sweep(Z %*% R, 2, b, `+`) 
pred_mat <- X %*% t(B)

#new_data$conf_low  <- apply(pred_mat, 1, quantile, 0.025)
#new_data$conf_high <- apply(pred_mat, 1, quantile, 0.975)

grp  <- interaction(new_data$med_group_final, new_data$relative_time, drop = TRUE)
gidx <- as.integer(grp)

gcounts <- tabulate(gidx, nbins = max(gidx))

pred_mat_avg <- rowsum(pred_mat, gidx, reorder = TRUE)
pred_mat_avg <- pred_mat_avg / gcounts

fitted_avg <- rowsum(new_data$fitted_values, gidx, reorder = TRUE) / gcounts
fitted_avg <- as.numeric(fitted_avg)

u <- vapply(sort(unique(gidx)), function(g) which(gidx == g)[1], integer(1))
key_df <- new_data[u, c("med_group_final", "relative_time")]

avg_data <- dplyr::tibble(
  med_group_final = key_df$med_group_final,
  relative_time   = key_df$relative_time,
  fitted_values   = fitted_avg,
  conf_low        = apply(pred_mat_avg, 1, quantile, 0.025),
  conf_high       = apply(pred_mat_avg, 1, quantile, 0.975)
) %>%
  dplyr::mutate(med_group_final = dplyr::recode(med_group_final,
    "met"  = "Metformin",
    "tir"  = "Tirzepatide",
    "sema" = "Semaglutide",
    "sglt" = "SGLT2"
  )) %>%
  dplyr::arrange(med_group_final, relative_time)

  p <- ggplot(avg_data, aes(x = relative_time, y = fitted_values, color = med_group_final)) +
    geom_line(size = 1.2) +
    geom_ribbon(aes(ymin = conf_low, ymax = conf_high, fill = med_group_final), alpha = 0.2, color = NA) +
    labs(
      x = "Time Relative to Drug Initiation (Months)",
      y = "Predicted Body Weight",
      color = "Medication Group",
      fill = "Medication Group",
      title = "Predicted Body Weight Over Time by Medication (Adjusted for COVID Status)"
    ) +
    scale_color_brewer(palette = "Dark2") +
    scale_fill_brewer(palette = "Dark2") +
    theme_minimal(base_size = 16) +
    theme(
      legend.position = "right",
      plot.title = element_text(size = 20, face = "bold"),
      axis.title = element_text(size = 18),
      axis.text = element_text(size = 14),
      legend.text = element_text(size = 14)
    )

  print(p)
  return(coef_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.f9626340-671f-4cec-aadf-3934d9e2f9d5"),
    processed_data=Input(rid="ri.foundry.main.dataset.156d66b6-afaf-4016-b26c-954f83fe0f86")
)
model_multi_med_before_covid <- function(processed_data) {
  library(dplyr)
  library(ggplot2)
  library(lme4)
  library(splines2)

  data <- processed_data %>% filter(COVID_status == "before_covid")

  time_range <- range(data$relative_time, na.rm = TRUE)

  spline_terms <- function(x, knot, boundary) {
    s <- bSpline(x, knots = knot, degree = 1, Boundary.knots = boundary)
    colnames(s) <- paste0("spline_knot", knot, "_", seq_len(ncol(s)))
    return(s[, 1:2])  # Only use first two columns
  }

  # Build splines for the original data
  s0 <- spline_terms(data$relative_time, 0, boundary = time_range)
  s3 <- spline_terms(data$relative_time, 3, boundary = time_range)
  s6 <- spline_terms(data$relative_time, 6, boundary = time_range)
  data <- cbind(data, s0, s3, s6)
  spline_names <- c(colnames(s0), colnames(s3), colnames(s6))

  # Model formula
  model_formula <- as.formula(paste(
    "avg_weight ~  med_group_final * relative_time +",
    paste(spline_names, collapse = " + "),
    "+ (1 | person_id / subclass)"
  ))

  # Fit the model
  model <- lmer(model_formula, data = data)
  print(summary(model))

  # Coefficient summary
  coef_summary <- summary(model)$coefficients
  conf_intervals <- confint(model, level = 0.95, method = "Wald")

  coef_df <- data.frame(
    Coefficient = rownames(coef_summary),
    Estimate = coef_summary[, 1],
    `CI Lower` = conf_intervals[4:14, 1],
    `CI Upper` = conf_intervals[4:14, 2]
  )

  # Create new data for prediction
  new_data <- expand.grid(
    person_id = 1,
    subclass = unique(data$subclass)[1],
    relative_time = seq(-12, 12, by = 1),
    med_group_final = c("met", "tir", "sema", "sglt")
  ) %>%
    mutate(
      person_id = as.integer(factor(paste(med_group_final))),
      med_group_final = factor(med_group_final, levels = c("met", "tir", "sema", "sglt"))
    )

  # Build splines for new data (using same boundary)
  s0_new <- spline_terms(new_data$relative_time, 0, boundary = time_range)
  s3_new <- spline_terms(new_data$relative_time, 3, boundary = time_range)
  s6_new <- spline_terms(new_data$relative_time, 6, boundary = time_range)
  colnames(s0_new) <- colnames(s0)
  colnames(s3_new) <- colnames(s3)
  colnames(s6_new) <- colnames(s6)
  new_data <- cbind(new_data, s0_new, s3_new, s6_new)

  # Predict fitted values from fixed effects
  new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

  # Bootstrap CIs using bootMer
  set.seed(123)  # For reproducibility
  boot_results <- bootMer(
    model,
    FUN = function(fit) predict(fit, newdata = new_data, re.form = NA),
    nsim = 100,  # Number of bootstrap replicates
    use.u = FALSE,
    type = "parametric",
    parallel = "no"
  )

  boot_preds <- boot_results$t
  new_data$conf_low <- apply(boot_preds, 2, quantile, 0.025)
  new_data$conf_high <- apply(boot_preds, 2, quantile, 0.975)

  # Average across COVID status (if needed)
  avg_data <- new_data %>%
    group_by(relative_time, med_group_final) %>%
    summarize(
      fitted_values = mean(fitted_values),
      conf_low = mean(conf_low),
      conf_high = mean(conf_high),
      .groups = "drop"
    ) %>%
    mutate(med_group_final = recode(med_group_final,
      "met" = "Metformin",
      "tir" = "Tirzepatide",
      "sema" = "Semaglutide",
      "sglt" = "SGLT2"
    ))

  # Plot
  p <- ggplot(avg_data, aes(x = relative_time, y = fitted_values, color = med_group_final)) +
    geom_line(size = 1.2) +
    geom_ribbon(aes(ymin = conf_low, ymax = conf_high, fill = med_group_final), alpha = 0.2, color = NA) +
    labs(
      x = "Time Relative to Drug Initiation (Months)",
      y = "Predicted Body Weight (kg)",
      color = "Medication Group",
      fill = "Medication Group",
      title = "Predicted Body Weight Over Time by Medication Before COVID Infection"
    ) +
    scale_color_brewer(palette = "Dark2") +
    scale_fill_brewer(palette = "Dark2") +
    theme_minimal(base_size = 16) +
    theme(
      legend.position = "right",
      plot.title = element_text(size = 20, face = "bold"),
      axis.title = element_text(size = 18),
      axis.text = element_text(size = 14),
      legend.text = element_text(size = 14)
    )

  print(p)
  return(coef_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.a3e9fba1-f683-475d-8548-a132d0fb725b"),
    processed_data_female_hiv=Input(rid="ri.foundry.main.dataset.665569cb-ccb9-41b5-a91c-66bc5249b625")
)
model_multi_med_female_hiv_after_covid <- function(processed_data_female_hiv) {
  library(dplyr)
  library(ggplot2)
  library(lme4)
  library(splines2)

  data <- processed_data_female_hiv %>% filter(COVID_status == "after_covid")

  # Save the boundary (range) of relative_time for consistent splines
  time_range <- range(data$relative_time, na.rm = TRUE)

  # Define spline term generator with fixed boundaries
  spline_terms <- function(x, knot, boundary) {
    s <- bSpline(x, knots = knot, degree = 1, Boundary.knots = boundary)
    colnames(s) <- paste0("spline_knot", knot, "_", seq_len(ncol(s)))
    return(s[, 1:2])  # Only use first two columns
  }

  # Build splines for the original data
  s0 <- spline_terms(data$relative_time, 0, boundary = time_range)
  s3 <- spline_terms(data$relative_time, 3, boundary = time_range)
  s6 <- spline_terms(data$relative_time, 6, boundary = time_range)
  data <- cbind(data, s0, s3, s6)
  spline_names <- c(colnames(s0), colnames(s3), colnames(s6))

  # Model formula
  model_formula <- as.formula(paste(
    "avg_weight ~  med_group_final * relative_time +",
    paste(spline_names, collapse = " + "),
    "+ (1 | person_id / subclass)"
  ))

  # Fit the model
  model <- lmer(model_formula, data = data)
  print(summary(model))

  # Coefficient summary
  coef_summary <- summary(model)$coefficients
  conf_intervals <- confint(model, level = 0.95, method = "Wald")

  coef_df <- data.frame(
    Coefficient = rownames(coef_summary),
    Estimate = coef_summary[, 1],
    `CI Lower` = conf_intervals[4:14, 1],
    `CI Upper` = conf_intervals[4:14, 2]
  )

  # Create new data for prediction
  new_data <- expand.grid(
    person_id = 1,
    subclass = unique(data$subclass)[1],
    relative_time = seq(-12, 12, by = 1),
    med_group_final = c("met", "tir", "sema", "sglt")
  ) %>%
    mutate(
      person_id = as.integer(factor(paste(med_group_final))),
      med_group_final = factor(med_group_final, levels = c("met", "tir", "sema", "sglt"))
    )

  # Build splines for new data (using same boundary)
  s0_new <- spline_terms(new_data$relative_time, 0, boundary = time_range)
  s3_new <- spline_terms(new_data$relative_time, 3, boundary = time_range)
  s6_new <- spline_terms(new_data$relative_time, 6, boundary = time_range)
  colnames(s0_new) <- colnames(s0)
  colnames(s3_new) <- colnames(s3)
  colnames(s6_new) <- colnames(s6)
  new_data <- cbind(new_data, s0_new, s3_new, s6_new)

  # Predict fitted values from fixed effects
  new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

  # Bootstrap CIs using bootMer
  set.seed(123)  # For reproducibility
  boot_results <- bootMer(
    model,
    FUN = function(fit) predict(fit, newdata = new_data, re.form = NA),
    nsim = 100,  # Number of bootstrap replicates
    use.u = FALSE,
    type = "parametric",
    parallel = "no"
  )

  boot_preds <- boot_results$t
  new_data$conf_low <- apply(boot_preds, 2, quantile, 0.025)
  new_data$conf_high <- apply(boot_preds, 2, quantile, 0.975)

  # Average across COVID status (if needed)
  avg_data <- new_data %>%
    group_by(relative_time, med_group_final) %>%
    summarize(
      fitted_values = mean(fitted_values),
      conf_low = mean(conf_low),
      conf_high = mean(conf_high),
      .groups = "drop"
    ) %>%
    mutate(med_group_final = recode(med_group_final,
      "met" = "Metformin",
      "tir" = "Tirzepatide",
      "sema" = "Semaglutide",
      "sglt" = "SGLT2"
    ))

  # Plot
  p <- ggplot(avg_data, aes(x = relative_time, y = fitted_values, color = med_group_final)) +
    geom_line(size = 1.2) +
    geom_ribbon(aes(ymin = conf_low, ymax = conf_high, fill = med_group_final), alpha = 0.2, color = NA) +
    labs(
      x = "Time Relative to Drug Initiation (Months)",
      y = "Predicted Body Weight (kg)",
      color = "Medication Group",
      fill = "Medication Group",
      title = "Predicted Body Weight Over Time by Medication After COVID Infection"
    ) +
    scale_color_brewer(palette = "Dark2") +
    scale_fill_brewer(palette = "Dark2") +
    theme_minimal(base_size = 16) +
    theme(
      legend.position = "right",
      plot.title = element_text(size = 20, face = "bold"),
      axis.title = element_text(size = 18),
      axis.text = element_text(size = 14),
      legend.text = element_text(size = 14)
    )

  print(p)
  return(coef_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.501293e6-0065-4ecc-b40d-1f16eacd9390"),
    processed_data_female_hiv=Input(rid="ri.foundry.main.dataset.665569cb-ccb9-41b5-a91c-66bc5249b625")
)
model_multi_med_female_hiv_before_covid_deprecated <- function(processed_data_female_hiv) {
  library(dplyr)
  library(ggplot2)
  library(lme4)
  library(splines2)

  data <- processed_data_female_hiv %>% filter(COVID_status == "before_covid")

  # Save the boundary (range) of relative_time for consistent splines
  time_range <- range(data$relative_time, na.rm = TRUE)

  # Define spline term generator with fixed boundaries
  spline_terms <- function(x, knot, boundary) {
    s <- bSpline(x, knots = knot, degree = 1, Boundary.knots = boundary)
    colnames(s) <- paste0("spline_knot", knot, "_", seq_len(ncol(s)))
    return(s[, 1:2])  # Only use first two columns
  }

  # Build splines for the original data
  s0 <- spline_terms(data$relative_time, 0, boundary = time_range)
  s3 <- spline_terms(data$relative_time, 3, boundary = time_range)
  s6 <- spline_terms(data$relative_time, 6, boundary = time_range)
  data <- cbind(data, s0, s3, s6)
  spline_names <- c(colnames(s0), colnames(s3), colnames(s6))

  # Model formula
  model_formula <- as.formula(paste(
    "avg_weight ~  med_group_final * relative_time +",
    paste(spline_names, collapse = " + "),
    "+ (1 | person_id / subclass)"
  ))

  # Fit the model
  model <- lmer(model_formula, data = data)
  print(summary(model))

  # Coefficient summary
  coef_summary <- summary(model)$coefficients
  conf_intervals <- confint(model, level = 0.95, method = "Wald")

  coef_df <- data.frame(
    Coefficient = rownames(coef_summary),
    Estimate = coef_summary[, 1],
    `CI Lower` = conf_intervals[4:14, 1],
    `CI Upper` = conf_intervals[4:14, 2]
  )

  # Create new data for prediction
  new_data <- expand.grid(
    person_id = 1,
    subclass = unique(data$subclass)[1],
    relative_time = seq(-12, 12, by = 1),
    med_group_final = c("met", "tir", "sema", "sglt")
  ) %>%
    mutate(
      person_id = as.integer(factor(paste(med_group_final))),
      med_group_final = factor(med_group_final, levels = c("met", "tir", "sema", "sglt"))
    )

  # Build splines for new data (using same boundary)
  s0_new <- spline_terms(new_data$relative_time, 0, boundary = time_range)
  s3_new <- spline_terms(new_data$relative_time, 3, boundary = time_range)
  s6_new <- spline_terms(new_data$relative_time, 6, boundary = time_range)
  colnames(s0_new) <- colnames(s0)
  colnames(s3_new) <- colnames(s3)
  colnames(s6_new) <- colnames(s6)
  new_data <- cbind(new_data, s0_new, s3_new, s6_new)

  # Predict fitted values from fixed effects
  new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

  # Bootstrap CIs using bootMer
  set.seed(123)  # For reproducibility
  boot_results <- bootMer(
    model,
    FUN = function(fit) predict(fit, newdata = new_data, re.form = NA),
    nsim = 100,  # Number of bootstrap replicates
    use.u = FALSE,
    type = "parametric",
    parallel = "no"
  )

  boot_preds <- boot_results$t
  new_data$conf_low <- apply(boot_preds, 2, quantile, 0.025)
  new_data$conf_high <- apply(boot_preds, 2, quantile, 0.975)

  # Average across COVID status (if needed)
  avg_data <- new_data %>%
    group_by(relative_time, med_group_final) %>%
    summarize(
      fitted_values = mean(fitted_values),
      conf_low = mean(conf_low),
      conf_high = mean(conf_high),
      .groups = "drop"
    ) %>%
    mutate(med_group_final = recode(med_group_final,
      "met" = "Metformin",
      "tir" = "Tirzepatide",
      "sema" = "Semaglutide",
      "sglt" = "SGLT2"
    ))

  # Plot
  p <- ggplot(avg_data, aes(x = relative_time, y = fitted_values, color = med_group_final)) +
    geom_line(size = 1.2) +
    geom_ribbon(aes(ymin = conf_low, ymax = conf_high, fill = med_group_final), alpha = 0.2, color = NA) +
    labs(
      x = "Time Relative to Drug Initiation (Months)",
      y = "Predicted Body Weight (kg)",
      color = "Medication Group",
      fill = "Medication Group",
      title = "Predicted Body Weight Over Time by Medication Before COVID Infection"
    ) +
    scale_color_brewer(palette = "Dark2") +
    scale_fill_brewer(palette = "Dark2") +
    theme_minimal(base_size = 16) +
    theme(
      legend.position = "right",
      plot.title = element_text(size = 20, face = "bold"),
      axis.title = element_text(size = 18),
      axis.text = element_text(size = 14),
      legend.text = element_text(size = 14)
    )

  print(p)
  return(coef_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.facefb9b-990e-481a-a96f-6bb0267f77f3"),
    Non_responder_data_final=Input(rid="ri.foundry.main.dataset.3aa9f4ad-23f4-4083-9b71-298765ece5e0")
)
non_responder_model <- function( Non_responder_data_final) {
  library(dplyr)
  library(ggplot2)
  library(lme4)
  library(splines2)

  data <- Non_responder_data_final

  # Save the boundary (range) of relative_time for consistent splines
  time_range <- range(data$relative_time, na.rm = TRUE)

  # Define spline term generator with fixed boundaries
  spline_terms <- function(x, knot, boundary) {
    s <- bSpline(x, knots = knot, degree = 1, Boundary.knots = boundary)
    colnames(s) <- paste0("spline_knot", knot, "_", seq_len(ncol(s)))
    return(s[, 1:2])  # Only use first two columns
  }

  # Build splines for the original data
  s0 <- spline_terms(data$relative_time, 0, boundary = time_range)
  s3 <- spline_terms(data$relative_time, 3, boundary = time_range)
  s6 <- spline_terms(data$relative_time, 6, boundary = time_range)
  data <- cbind(data, s0, s3, s6)
  spline_names <- c(colnames(s0), colnames(s3), colnames(s6))

  # Model formula
  model_formula <- as.formula(paste(
    "avg_weight ~ COVID_status + med_group_final * relative_time +",
    paste(spline_names, collapse = " + "),
    "+ (1 | person_id / subclass)"
  ))

  # Fit the model
  model <- lmer(model_formula, data = data)
  print(summary(model))

  # Coefficient summary
  coef_summary <- summary(model)$coefficients
  conf_intervals <- confint(model, level = 0.95, method = "Wald")

  coef_df <- data.frame(
    Coefficient = rownames(coef_summary),
    Estimate = coef_summary[, 1],
    `CI Lower` = conf_intervals[4:15, 1],
    `CI Upper` = conf_intervals[4:15, 2]
  )

  # Create new data for prediction
  new_data <- expand.grid(
    person_id = 1,
    subclass = unique(data$subclass)[1],
    relative_time = seq(-12, 12, by = 1),
    med_group_final = c("met", "tir", "sema", "sglt"),
    COVID_status = c("before_covid", "after_covid")
  ) %>%
    mutate(
      person_id = as.integer(factor(paste(med_group_final, COVID_status))),
      med_group_final = factor(med_group_final, levels = c("met", "tir", "sema", "sglt")),
      COVID_status = factor(COVID_status, levels = c("before_covid", "after_covid"))
    )

  # Build splines for new data (using same boundary)
  s0_new <- spline_terms(new_data$relative_time, 0, boundary = time_range)
  s3_new <- spline_terms(new_data$relative_time, 3, boundary = time_range)
  s6_new <- spline_terms(new_data$relative_time, 6, boundary = time_range)
  colnames(s0_new) <- colnames(s0)
  colnames(s3_new) <- colnames(s3)
  colnames(s6_new) <- colnames(s6)
  new_data <- cbind(new_data, s0_new, s3_new, s6_new)

  # Predict fitted values from fixed effects
  new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

  # Bootstrap CIs using bootMer
  set.seed(123)  # For reproducibility
  boot_results <- bootMer(
    model,
    FUN = function(fit) predict(fit, newdata = new_data, re.form = NA),
    nsim = 100,  # Number of bootstrap replicates
    use.u = FALSE,
    type = "parametric",
    parallel = "no"
  )

  boot_preds <- boot_results$t
  new_data$conf_low <- apply(boot_preds, 2, quantile, 0.025)
  new_data$conf_high <- apply(boot_preds, 2, quantile, 0.975)

  # Average across COVID status (if needed)
  avg_data <- new_data %>%
    group_by(relative_time, med_group_final) %>%
    summarize(
      fitted_values = mean(fitted_values),
      conf_low = mean(conf_low),
      conf_high = mean(conf_high),
      .groups = "drop"
    ) %>%
    mutate(med_group_final = recode(med_group_final,
      "met" = "Metformin",
      "tir" = "Tirzepatide",
      "sema" = "Semaglutide",
      "sglt" = "SGLT2"
    ))

  # Plot
  p <- ggplot(avg_data, aes(x = relative_time, y = fitted_values, color = med_group_final)) +
    geom_line(size = 1.2) +
    geom_ribbon(aes(ymin = conf_low, ymax = conf_high, fill = med_group_final), alpha = 0.2, color = NA) +
    labs(
      x = "Time Relative to Drug Initiation (Months)",
      y = "Predicted Body Weight",
      color = "Medication Group",
      fill = "Medication Group",
      title = "Predicted Body Weight Over Time by Medication (Adjusted for COVID Status)"
    ) +
    scale_color_brewer(palette = "Dark2") +
    scale_fill_brewer(palette = "Dark2") +
    theme_minimal(base_size = 16) +
    theme(
      legend.position = "right",
      plot.title = element_text(size = 20, face = "bold"),
      axis.title = element_text(size = 18),
      axis.text = element_text(size = 14),
      legend.text = element_text(size = 14)
    )

  print(p)
  return(coef_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.637e6971-67e7-4c0b-978d-a8db6fb5ea4f"),
    processed_data=Input(rid="ri.foundry.main.dataset.156d66b6-afaf-4016-b26c-954f83fe0f86")
)
non_responder_summary <- function(processed_data) {

    library(dplyr)

  met = processed_data %>%
    filter(!is.na(earliest_metformin_date)) %>%
    mutate(
      start_date = as.Date(earliest_metformin_date),
      time_from_start = as.numeric(as.Date(date) - start_date)
    ) %>%
    group_by(person_id) %>%
    summarise(
      last_weight_before = max(avg_weight[time_from_start < 0], na.rm = TRUE),
      last_weight_within_year = max(avg_weight[time_from_start <= 365 & time_from_start >= 0], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(weight_change = (last_weight_within_year - last_weight_before)/last_weight_before*100) %>%
    mutate(non_responder = ifelse(weight_change >=-5, TRUE, FALSE)) %>%
    summarise(non_responders = sum(non_responder, na.rm = TRUE),total_people = n(),med_group = "met")

  tir = processed_data %>%
    # Filter rows where the medicine start date is not NA
    filter(!is.na(earliest_tirzepatide_date)) %>%
    # Calculate the time difference from the medicine start date
    mutate(
      start_date = as.Date(earliest_tirzepatide_date),
      time_from_start = as.numeric(as.Date(date) - start_date)
    ) %>%
    # Select weights before and within one year of the start date
    group_by(person_id) %>%
    summarise(
      last_weight_before = max(avg_weight[time_from_start < 0], na.rm = TRUE),
      last_weight_within_year = max(avg_weight[time_from_start <= 365 & time_from_start >= 0], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    # Calculate weight change
    mutate(weight_change = (last_weight_within_year - last_weight_before)/last_weight_before*100) %>%
    # Classify non-responders (e.g., no weight loss or weight gain)
    mutate(non_responder = ifelse(weight_change >= -5, TRUE, FALSE)) %>%
    # Count non-responders
    summarise(non_responders = sum(non_responder, na.rm = TRUE),total_people = n(),med_group = "tir")

  sglt = processed_data %>%
    # Filter rows where the medicine start date is not NA
    filter(!is.na(earliest_SGLT_2_date)) %>%
    # Calculate the time difference from the medicine start date
    mutate(
      start_date = as.Date(earliest_SGLT_2_date),
      time_from_start = as.numeric(as.Date(date) - start_date)
    ) %>%
    # Select weights before and within one year of the start date
    group_by(person_id) %>%
    summarise(
      last_weight_before = max(avg_weight[time_from_start < 0], na.rm = TRUE),
      last_weight_within_year = max(avg_weight[time_from_start <= 365 & time_from_start >= 0], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    # Calculate weight change
    mutate(weight_change = (last_weight_within_year - last_weight_before)/last_weight_before*100) %>%
    # Classify non-responders (e.g., no weight loss or weight gain)
    mutate(non_responder = ifelse(weight_change >= -5, TRUE, FALSE)) %>%
    # Count non-responders
    summarise(non_responders = sum(non_responder, na.rm = TRUE),total_people = n(),med_group = "sglt")

  sema = processed_data %>%
    # Filter rows where the medicine start date is not NA
    filter(!is.na(earliest_semaglutide_date)) %>%
    # Calculate the time difference from the medicine start date
    mutate(
      start_date = as.Date(earliest_semaglutide_date),
      time_from_start = as.numeric(as.Date(date) - start_date)
    ) %>%
    # Select weights before and within one year of the start date
    group_by(person_id) %>%
    summarise(
      last_weight_before = max(avg_weight[time_from_start < 0], na.rm = TRUE),
      last_weight_within_year = max(avg_weight[time_from_start <= 365 & time_from_start >= 0], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    # Calculate weight change
    mutate(weight_change = (last_weight_within_year - last_weight_before)/last_weight_before*100) %>%
    # Classify non-responders (e.g., no weight loss or weight gain)
    mutate(non_responder = ifelse(weight_change >= -5, TRUE, FALSE)) %>%
    # Count non-responders
    summarise(non_responders = sum(non_responder, na.rm = TRUE),total_people = n(),med_group = "sema")

 results <- rbind(met,tir,sglt,sema) %>% mutate(prop =(total_people- non_responders)/total_people*100)

 return(results)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.92c4b3f5-b341-4612-986a-1bf8e31969ff"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prior_use_table_df <- function(Wide_main_dataset, Height_weight_wide, allow_same_day = FALSE) {

  selected_patients <- dplyr::filter(
    Height_weight_wide,
    (weight_before_metformin    == 1 & weight_after_metformin    == 1) |
    (weight_before_tirzepatide  == 1 & weight_after_tirzepatide  == 1) |
    (weight_before_semaglutide  == 1 & weight_after_semaglutide  == 1) |
    (weight_before_SGLT_2       == 1 & weight_after_SGLT_2       == 1)
  ) |>
    dplyr::select(
      person_id,
      weight_before_metformin,    weight_after_metformin,
      weight_before_tirzepatide,  weight_after_tirzepatide,
      weight_before_semaglutide,  weight_after_semaglutide,
      weight_before_SGLT_2,       weight_after_SGLT_2
    )

  df <- selected_patients |>
    dplyr::left_join(Wide_main_dataset, by = "person_id") |>
    dplyr::distinct(person_id, .keep_all = TRUE)

  cmp <- if (allow_same_day) {
    function(a, b) !is.na(a) & !is.na(b) & a <= b
  } else {
    function(a, b) !is.na(a) & !is.na(b) & a <  b
  }

  tir  <- dplyr::filter(df,  weight_before_tirzepatide == 1, weight_after_tirzepatide == 1,
                        !is.na(earliest_tirzepatide_date))
  sema <- dplyr::filter(df,  weight_before_semaglutide == 1, weight_after_semaglutide == 1,
                        !is.na(earliest_semaglutide_date))
  sglt <- dplyr::filter(df,  weight_before_SGLT_2      == 1, weight_after_SGLT_2      == 1,
                        !is.na(earliest_SGLT_2_date))

  n_tir  <- nrow(tir)
  n_sema <- nrow(sema)
  n_sglt <- nrow(sglt)

  n_pct <- function(n, d) {
    if (is.na(d) || d == 0) sprintf("%d (NA%%)", n) else sprintf("%d (%.1f%%)", n, 100 * n / d)
  }

  # --- Prior use counts ---
  # Before TIR: prior SEMA / SGLT2 / MET
  tir_sema <- sum(cmp(tir$earliest_semaglutide_date, tir$earliest_tirzepatide_date))
  tir_sglt <- sum(cmp(tir$earliest_SGLT_2_date,      tir$earliest_tirzepatide_date))
  tir_met  <- sum(cmp(tir$earliest_metformin_date,   tir$earliest_tirzepatide_date))

  # Before SEMA: prior SGLT2 / MET
  sema_sglt <- sum(cmp(sema$earliest_SGLT_2_date,    sema$earliest_semaglutide_date))
  sema_met  <- sum(cmp(sema$earliest_metformin_date, sema$earliest_semaglutide_date))

  # Before SGLT2: prior MET
  sglt_met  <- sum(cmp(sglt$earliest_metformin_date, sglt$earliest_SGLT_2_date))

  # --- Assemble wide data.frame (fixed columns in requested order) ---
  out <- data.frame(
    Index_Group       = c("Tirzepatide", "Semaglutide", "SGLT2"),
    Denominator_N     = c(n_tir, n_sema, n_sglt),

    # For TIR row: fill all three; other rows: NA where not requested
    Prior_Semaglutide = c(n_pct(tir_sema, n_tir),
                          NA_character_,
                          NA_character_),
    Prior_SGLT2       = c(n_pct(tir_sglt, n_tir),
                          n_pct(sema_sglt, n_sema),
                          NA_character_),
    Prior_Metformin   = c(n_pct(tir_met,  n_tir),
                          n_pct(sema_met, n_sema),
                          n_pct(sglt_met, n_sglt)),
    stringsAsFactors = FALSE
  )

  return(out)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.11725f3e-7071-480a-a411-021393af2a3b"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_sema_met <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)
    library(ggplot2)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_semaglutide == 1 & weight_after_semaglutide == 1)) %>%
  mutate(med = ifelse(weight_before_semaglutide == 1 & weight_after_semaglutide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)  # Handle missing values

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          ))
          
match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.23198caf-3d7b-45f1-ba52-e798d3bafbfc"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_sema_met_controlled_covid <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)
    library(ggplot2)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_semaglutide == 1 & weight_after_semaglutide == 1)) %>%
  mutate(med = ifelse(weight_before_semaglutide == 1 & weight_after_semaglutide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
    drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med) 

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          ))
          
match_data <- match.data(m.out)
plot(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          )) 
return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.97a3a752-75cf-4b62-b2db-7ee6b881ad0c"),
    Height_weight_bmi_long_nd=Input(rid="ri.foundry.main.dataset.27152617-ac6d-443a-9c6e-287cce236f66"),
    prop_score_sema_met_controlled_covid_nd=Input(rid="ri.foundry.main.dataset.81ab969a-43f6-40ea-8eea-a7b01e025253")
)
prop_score_sema_met_controlled_covid_data_nd_1 <- function(Height_weight_bmi_long_nd,prop_score_sema_met_controlled_covid_nd) {
  
    library(dplyr)

  dat_visit_date <- Height_weight_bmi_long_nd
  
  prop_score_sema_met_controlled_covid <- prop_score_sema_met_controlled_covid_nd %>%
    left_join(dat_visit_date, by = "person_id")
  
  selected_columns <- c(
    "person_id", "date", "avg_weight", "med", 
    "earliest_metformin_date", "earliest_semaglutide_date", 
    "subclass", "COVID_first_poslab_or_diagnosis_date", 
    "sex", "ANY_HIV"
  )
  
  prop_score_sema_met_controlled_covid <- prop_score_sema_met_controlled_covid %>%
    select(all_of(selected_columns))
  
  return(prop_score_sema_met_controlled_covid)
  
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.cfd2c649-4d0a-4056-b965-35d535b5af55"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_sema_met_controlled_covid_female_hiv <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)
    library(ggplot2)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_semaglutide == 1 & weight_after_semaglutide == 1)) %>%
  mutate(med = ifelse(weight_before_semaglutide == 1 & weight_after_semaglutide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter( sex == "FEMALE" & ANY_HIV==1) %>% 
    drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med) 

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)
# image: svg
print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          ))
          
match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.1c4ca3c4-559f-45a7-a15d-93594a95677b"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_sema_met_controlled_covid_female_nonhiv <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)
    library(ggplot2)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_semaglutide == 1 & weight_after_semaglutide == 1)) %>%
  mutate(med = ifelse(weight_before_semaglutide == 1 & weight_after_semaglutide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter(sex == "FEMALE" & ANY_HIV==0) %>% 
    drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med) 

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          ))
          
match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.21a5b5cd-9580-4a1b-b25b-81ec5092caeb"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_sema_met_controlled_covid_male_hiv <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)
    library(ggplot2)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_semaglutide == 1 & weight_after_semaglutide == 1)) %>%
  mutate(med = ifelse(weight_before_semaglutide == 1 & weight_after_semaglutide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter( sex == "MALE" & ANY_HIV==1) %>% 
    drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)  # Handle missing values

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          ))
          
match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.221d2b79-3b69-4bf1-8ec1-77cc6d049cb7"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_sema_met_controlled_covid_male_nonhiv <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)
    library(ggplot2)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_semaglutide == 1 & weight_after_semaglutide == 1)) %>%
  mutate(med = ifelse(weight_before_semaglutide == 1 & weight_after_semaglutide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter(sex == "MALE" & ANY_HIV==0) %>% 
    drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)  # Handle missing values

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          ))
          
match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.81ab969a-43f6-40ea-8eea-a7b01e025253"),
    Height_weight_wide_nd=Input(rid="ri.foundry.main.dataset.6b9f9461-9baa-4f09-b37f-b6fe3849e96c"),
    Wide_main_dataset_nondiabete=Input(rid="ri.foundry.main.dataset.8967fde8-2b27-40c0-8019-7d81ea11a0ee")
)
prop_score_sema_met_controlled_covid_nd <- function(Height_weight_wide_nd, Wide_main_dataset_nondiabete) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)
    library(ggplot2)

selected_patients <- Height_weight_wide_nd %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_semaglutide == 1 & weight_after_semaglutide == 1)) %>%
  mutate(med = ifelse(weight_before_semaglutide == 1 & weight_after_semaglutide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset_nondiabete, by = "person_id") %>% 
    drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          ))
          
match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.26dd51c1-4fc8-42a4-9fc1-f1a5d63fda2d"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_sema_met_female_hivN <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_semaglutide == 1 & weight_after_semaglutide == 1)) %>%
  mutate(med = ifelse(weight_before_semaglutide == 1 & weight_after_semaglutide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter(ANY_HIV == 0 & sex == "FEMALE" & is.na(COVID_first_poslab_or_diagnosis_date) == F) %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)  # Handle missing values

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE))

match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.8bca61ec-1729-4ca9-bad0-fae6f6536cb8"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_sema_met_female_hivP <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_semaglutide == 1 & weight_after_semaglutide == 1)) %>%
  mutate(med = ifelse(weight_before_semaglutide == 1 & weight_after_semaglutide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter(ANY_HIV == 1 & sex == "FEMALE" & is.na(COVID_first_poslab_or_diagnosis_date) == F) %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)  # Handle missing values

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE))

match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.6fd4f0ce-969a-4b41-b9ba-e3b1065e280e"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_sema_met_male_hivN <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_semaglutide == 1 & weight_after_semaglutide == 1)) %>%
  mutate(med = ifelse(weight_before_semaglutide == 1 & weight_after_semaglutide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter(ANY_HIV == 0 & sex == "MALE" & is.na(COVID_first_poslab_or_diagnosis_date) == F) %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)  # Handle missing values

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE))

match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.5aad3e8a-bdfa-47e3-a59f-86d54ebca600"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_sema_met_male_hivP <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_semaglutide == 1 & weight_after_semaglutide == 1)) %>%
  mutate(med = ifelse(weight_before_semaglutide == 1 & weight_after_semaglutide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter(ANY_HIV == 1 & sex == "MALE" & is.na(COVID_first_poslab_or_diagnosis_date) == F) %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)  # Handle missing values

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE))

match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.43ef3152-d0c3-4beb-b12a-d1ba2f135db3"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_sema_tir_controlled_covid_hivN <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)
    library(ggplot2)

#sema is the reference
selected_patients <- Height_weight_wide %>%
  filter((weight_before_semaglutide == 1 & weight_after_semaglutide == 1) |
        (weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1)) %>%
  mutate(med = ifelse(weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
 #filter( is.na(COVID_first_poslab_or_diagnosis_date) == F & ANY_HIV == 0) %>% 
  filter(ANY_HIV == 0) %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          ))

match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.76527b66-9e71-4db7-b882-25b9a2d9a808"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_sema_tir_controlled_covid_hivP <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)
    library(ggplot2)

#sema is the reference
selected_patients <- Height_weight_wide %>%
  filter((weight_before_semaglutide == 1 & weight_after_semaglutide == 1) |
        (weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1)) %>%
  mutate(med = ifelse(weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter(ANY_HIV == 1) %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          ))

match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.d524dcb1-12ab-4d22-a7da-c8071eb3a3cc"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_sglt_met <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)
    library(ggplot2)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1)) %>%
  mutate(med = ifelse(weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)  # Handle missing values

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          ))
          
match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.b0124de0-8cae-4921-8be0-90db9d492dd8"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_sglt_met_controlled_covid <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)
    library(ggplot2)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1)) %>%
  mutate(med = ifelse(weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med) 

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          ))
          
match_data <- match.data(m.out)
plot(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          )) 
return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.b8b9f50d-2e27-4fd6-b3bc-c2e8aacf5220"),
    Height_weight_bmi_long_nd=Input(rid="ri.foundry.main.dataset.27152617-ac6d-443a-9c6e-287cce236f66"),
    prop_score_sglt_met_controlled_covid_nd=Input(rid="ri.foundry.main.dataset.e1e9b921-6d26-4069-83ad-8fdfedc24b5c")
)
prop_score_sglt_met_controlled_covid_data_nd <- function(Height_weight_bmi_long_nd,prop_score_sglt_met_controlled_covid_nd) {
  
    library(dplyr)

  dat_visit_date <- Height_weight_bmi_long_nd
  
  prop_score_sglt_met_controlled_covid <- prop_score_sglt_met_controlled_covid_nd %>%
    left_join(dat_visit_date, by = "person_id")
  
  selected_columns <- c(
    "person_id", "date", "avg_weight", "med", 
    "earliest_metformin_date", "earliest_SGLT_2_date", 
    "subclass", "COVID_first_poslab_or_diagnosis_date", 
    "sex", "ANY_HIV"
  )
  
  prop_score_sglt_met_controlled_covid <- prop_score_sglt_met_controlled_covid %>%
    select(all_of(selected_columns))
  
  return(prop_score_sglt_met_controlled_covid)
  
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.f0721190-30c9-4553-abbb-d4f1d2f8563c"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_sglt_met_controlled_covid_female_hiv <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)
    library(ggplot2)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1)) %>%
  mutate(med = ifelse(weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter(sex == "FEMALE" & ANY_HIV==1) %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med) 

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          ))
          
match_data <- match.data(m.out)
plot(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          )) 
return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.87615c8b-52ba-4601-9942-fd38f96be43b"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_sglt_met_controlled_covid_female_nonhiv <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)
    library(ggplot2)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 0) |
        (weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1)) %>%
  mutate(med = ifelse(weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter(sex == "FEMALE" & ANY_HIV==0) %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med) 

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          ))
          
match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.3bae4908-01d2-40ba-bef3-e1754a14caec"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_sglt_met_controlled_covid_male_hiv <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)
    library(ggplot2)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1)) %>%
  mutate(med = ifelse(weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter(sex == "MALE" & ANY_HIV==1) %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)  # Handle missing values

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          ))
          
match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.de205bff-bc47-4f44-9e26-ff7a48a23359"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_sglt_met_controlled_covid_male_nonhiv <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)
    library(ggplot2)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1)) %>%
  mutate(med = ifelse(weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter( sex == "MALE" & ANY_HIV==0) %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)  # Handle missing values

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          ))
          
match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.e1e9b921-6d26-4069-83ad-8fdfedc24b5c"),
    Height_weight_wide_nd=Input(rid="ri.foundry.main.dataset.6b9f9461-9baa-4f09-b37f-b6fe3849e96c"),
    Wide_main_dataset_nondiabete=Input(rid="ri.foundry.main.dataset.8967fde8-2b27-40c0-8019-7d81ea11a0ee")
)
prop_score_sglt_met_controlled_covid_nd <- function(Height_weight_wide_nd, Wide_main_dataset_nondiabete) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)
    library(ggplot2)

selected_patients <- Height_weight_wide_nd %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1)) %>%
  mutate(med = ifelse(weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset_nondiabete, by = "person_id") %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med) 

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          ))
          
match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.a603850c-064f-4787-851f-1690a93a9576"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_sglt_met_female_hivN <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1)) %>%
  mutate(med = ifelse(weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter(ANY_HIV == 0 & sex == "FEMALE" & is.na(COVID_first_poslab_or_diagnosis_date) == F) %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)  # Handle missing values

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE))

match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.8d7b7739-e9ba-4bf9-8f81-3204a7f9c7b4"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_sglt_met_female_hivP <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1)) %>%
  mutate(med = ifelse(weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter(ANY_HIV == 1 & sex == "FEMALE" & is.na(COVID_first_poslab_or_diagnosis_date) == F) %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)  # Handle missing values

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE))

match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.091d0a48-706f-41a3-8232-b9e99c317286"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_sglt_met_male_hivN <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1)) %>%
  mutate(med = ifelse(weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter(ANY_HIV == 0 & sex == "MALE" & is.na(COVID_first_poslab_or_diagnosis_date) == F) %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)  # Handle missing values

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE))

match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.37830505-7368-4750-9567-7aef262b33e1"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_sglt_met_male_hivP <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1)) %>%
  mutate(med = ifelse(weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter(ANY_HIV == 1 & sex == "MALE" & is.na(COVID_first_poslab_or_diagnosis_date) == F) %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)  # Handle missing values

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE))

match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.83520088-767b-4dd5-9c68-7a25113c692f"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_tir_met <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)
    library(ggplot2)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1)) %>%
  mutate(med = ifelse(weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)  

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          ))

match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.3716c60a-1e8a-4e0f-8fcc-c8b6f1c56289"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_tir_met_controlled_covid <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)
    library(ggplot2)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1)) %>%
  mutate(med = ifelse(weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)


m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          ))

match_data <- match.data(m.out)
plot(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          )) 
return(match_data)


}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.adb4f73c-d05e-4464-bf34-9c5267bf7e2c"),
    Height_weight_bmi_long_nd=Input(rid="ri.foundry.main.dataset.27152617-ac6d-443a-9c6e-287cce236f66"),
    prop_score_tir_met_controlled_covid_nd=Input(rid="ri.foundry.main.dataset.0277e244-a2b0-44c4-8a07-748fd41d97cf")
)

prop_score_tir_met_controlled_covid_data_nd <- function(Height_weight_bmi_long_nd, prop_score_tir_met_controlled_covid_nd) {
    library(dplyr)

  dat_visit_date <- Height_weight_bmi_long_nd
  
  prop_score_tir_met_controlled_covid <- prop_score_tir_met_controlled_covid_nd %>%
    left_join(dat_visit_date, by = "person_id")
  
  selected_columns <- c(
    "person_id", "date", "avg_weight", "med", 
    "earliest_metformin_date", "earliest_tirzepatide_date", 
    "subclass", "COVID_first_poslab_or_diagnosis_date", 
    "sex", "ANY_HIV"
  )
  
  prop_score_tir_met_controlled_covid <- prop_score_tir_met_controlled_covid %>%
    select(all_of(selected_columns))
  
  return(prop_score_tir_met_controlled_covid)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.6f46f167-f33b-4c31-8b04-af4d690d91cc"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_tir_met_controlled_covid_female_hiv <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)
    library(ggplot2)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1)) %>%
  mutate(med = ifelse(weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter( sex == "FEMALE" & ANY_HIV==1) %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)  

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          ))

match_data <- match.data(m.out)

# image: svg
plot(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          )) 

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.ad97f3b6-5a5b-43b2-b9d1-c665a33b8fa9"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_tir_met_controlled_covid_female_nonhiv <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)
    library(ggplot2)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1)) %>%
  mutate(med = ifelse(weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter( sex == "FEMALE" & ANY_HIV==0) %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med) 

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          ))

match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.bfe9064d-af8b-4dbd-a169-91e90c09d950"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_tir_met_controlled_covid_male_hiv <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)
    library(ggplot2)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1)) %>%
  mutate(med = ifelse(weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter( sex == "MALE" & ANY_HIV==1) %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med) 

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          ))

match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.e54c8a87-84b6-4612-a672-ab52fbe199be"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_tir_met_controlled_covid_male_nonhiv <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)
    library(ggplot2)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1)) %>%
  mutate(med = ifelse(weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter(sex == "MALE" & ANY_HIV==0) %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)  # Handle missing values

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          ))

match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.0277e244-a2b0-44c4-8a07-748fd41d97cf"),
    Height_weight_wide_nd=Input(rid="ri.foundry.main.dataset.6b9f9461-9baa-4f09-b37f-b6fe3849e96c"),
    Wide_main_dataset_nondiabete=Input(rid="ri.foundry.main.dataset.8967fde8-2b27-40c0-8019-7d81ea11a0ee")
)
prop_score_tir_met_controlled_covid_nd <- function(Height_weight_wide_nd, Wide_main_dataset_nondiabete) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)
    library(ggplot2)

selected_patients <- Height_weight_wide_nd %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1)) %>%
  mutate(med = ifelse(weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset_nondiabete, by = "person_id") %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)  

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE)+ theme(
            axis.text.x = element_text(size = 14),
            axis.text.y = element_text(size = 14),
            axis.title.x = element_text(size = 16),
            axis.title.y = element_text(size = 16),
            plot.title = element_text(size = 18, face = "bold"),
            legend.text = element_text(size = 14),
            legend.title = element_text(size = 15)
          ))

match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.f7bbff0b-a993-4e53-af99-115508ef18e9"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_tir_met_female_hivN <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1)) %>%
  mutate(med = ifelse(weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter(ANY_HIV == 0 & sex == "FEMALE" & is.na(COVID_first_poslab_or_diagnosis_date) == F) %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)  # Handle missing values

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE))

match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.793abcae-4d89-4c02-86ad-73f136579606"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_tir_met_female_hivP <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1)) %>%
  mutate(med = ifelse(weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter(ANY_HIV == 1 & sex == "FEMALE" & is.na(COVID_first_poslab_or_diagnosis_date) == F) %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)  # Handle missing values

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE))

match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.e784b0fd-6942-4e3b-8cdc-e64d0a0333ca"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_tir_met_male_hivN <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1)) %>%
  mutate(med = ifelse(weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter(ANY_HIV == 0 & sex == "MALE"& is.na(COVID_first_poslab_or_diagnosis_date) == F) %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)  # Handle missing values

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE))

match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.b524071d-0dbd-4cec-ab06-13bbafba1de7"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
prop_score_tir_met_male_hivP <- function(Height_weight_wide, Wide_main_dataset) {
    library(dplyr)
    library(MatchIt)
    library(cobalt)
    library(tidyr)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1)) %>%
  mutate(med = ifelse(weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1, 1, 0)) %>% 
  select(person_id, med)

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>% 
  filter(ANY_HIV == 1 & sex == "MALE" & is.na(COVID_first_poslab_or_diagnosis_date) == F) %>% 
  drop_na(current_age, race_ethnicity, BMI_max_observed_or_calculated, MAX_CCI, med)  # Handle missing values

m.out <- matchit(med ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI,
                 data = df, method = "nearest", ratio = 1)

print(love.plot(bal.tab(m.out, m.threshold = 0.1), stat = "mean.diffs", abs = FALSE))

match_data <- match.data(m.out)

return(match_data)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.eaa1c429-a536-49c0-b42c-2b8055992a99"),
    data_responder_flag=Input(rid="ri.foundry.main.dataset.e7e8d0e3-9f5f-461d-ad14-99d171d4d2ba")
)
responder_model <- function(data_responder_flag) {
    library(tidyr)
    library(dplyr)

    data_responder_flag <- data_responder_flag %>% mutate(med = relevel(as.factor(med), ref = "met"), month3_responder = ifelse(month3_responder == TRUE, 0, 1))

    model <- glm(month3_responder ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI + med, data = data_responder_flag, family = binomial(link = "logit")
)
or <- exp(coef(model))
ci <- exp(confint(model))

odds_ratio_df <- data.frame(
  term = names(or),
  OR = round(or, 3),
  CI_lower = round(ci[, 1], 3),
  CI_upper = round(ci[, 2], 3)
)

odds_ratio_med_only <- odds_ratio_df %>%
  dplyr::filter(grepl("^med", term))

return(odds_ratio_med_only)
  
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.4327d394-5928-49eb-9311-5e25f30316b5"),
    data_responder_flag=Input(rid="ri.foundry.main.dataset.e7e8d0e3-9f5f-461d-ad14-99d171d4d2ba")
)
responder_model12 <- function(data_responder_flag) {
    library(tidyr)
    library(dplyr)

    data_responder_flag <- data_responder_flag %>% mutate(med = relevel(as.factor(med), ref = "met"), month12_responder = ifelse(month12_responder == TRUE, 0, 1))

    model <- glm(month12_responder ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI + med, data = data_responder_flag, family = binomial(link = "logit")
)
or <- exp(coef(model))
ci <- exp(confint(model))

odds_ratio_df <- data.frame(
  term = names(or),
  OR = round(or, 3),
  CI_lower = round(ci[, 1], 3),
  CI_upper = round(ci[, 2], 3)
)

odds_ratio_med_only <- odds_ratio_df %>%
  dplyr::filter(grepl("^med", term))

return(odds_ratio_med_only)
  
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.e34eba0b-a6bc-4cf5-8f8a-d40b7c1352ef"),
    data_responder_flag=Input(rid="ri.foundry.main.dataset.e7e8d0e3-9f5f-461d-ad14-99d171d4d2ba")
)
responder_model6 <- function(data_responder_flag) {
    library(tidyr)
    library(dplyr)

    data_responder_flag <- data_responder_flag %>% mutate(med = relevel(as.factor(med), ref = "met"), month6_responder = ifelse(month6_responder == TRUE, 0, 1))

    model <- glm(month6_responder ~ current_age + race_ethnicity + BMI_max_observed_or_calculated + MAX_CCI + med, data = data_responder_flag, family = binomial(link = "logit")
)
or <- exp(coef(model))
ci <- exp(confint(model))

odds_ratio_df <- data.frame(
  term = names(or),
  OR = round(or, 3),
  CI_lower = round(ci[, 1], 3),
  CI_upper = round(ci[, 2], 3)
)

odds_ratio_med_only <- odds_ratio_df %>%
  dplyr::filter(grepl("^med", term))

return(odds_ratio_med_only)
  
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.c27d9d68-324a-409b-a32c-ee2aaef199cd"),
    prop_score_sema_met_data=Input(rid="ri.foundry.main.dataset.f80da6bb-ef5f-43ff-b564-396e4aadc4ea")
)
sema_effect_model <- function(prop_score_sema_met_data) {
      library(dplyr)
    library(ggplot2)
    library(lme4)
    library(splines2)

data <- prop_score_sema_met_data %>% filter(is.na(avg_weight)== F)

summary <- data %>% 
mutate(med = ifelse(med == 0,"met","sema"),
avg_weight = as.numeric(avg_weight)) %>% 
group_by(med) %>% 
summarize(
    mean_weight = mean(avg_weight),
    median_weight = median(avg_weight),
    min_weight = min(avg_weight),
    max_weight = max(avg_weight)
)
print(summary)

data$relative_time <- with(data, ifelse(med == 1 & !is.na(earliest_semaglutide_date),
                                        as.numeric((date - earliest_semaglutide_date) / 30),
                                 ifelse(med == 0 & !is.na(earliest_metformin_date),
                                        as.numeric((date - earliest_metformin_date) / 30), 
                                        NA))) 
                                        

data <- data %>% filter(relative_time <=12 & relative_time >=-12) # goes back to max 12 months ago

data$relative_time <- as.numeric(data$relative_time)
data$med <- as.factor(data$med)

data$spline_term_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))

model <- lmer(avg_weight ~ 
                med * relative_time  + 
                spline_term_0 + 
                spline_term_3 +  
                spline_term_6 +  
                (1 | person_id/subclass),  
              data = data)

print(summary(model))

coef_summary <- summary(model)$coefficients

print(coef_summary)
print(rownames(coef_summary))
print(coef_summary[, 1])
conf_intervals <- confint(model, level = 0.95,method = "Wald")
print(conf_intervals[,1])
print(conf_intervals[,2])

coef_df <- data.frame(
  Coefficient = rownames(coef_summary),
  Estimate = coef_summary[, 1],
  `CI Lower` = conf_intervals[4:10, 1],
  `CI Upper` = conf_intervals[4:10, 2]
)

new_data <- expand.grid(
  person_id = 1,  
  subclass = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1),
  med = c(0,1)  
) %>% 
mutate(
    person_id = ifelse(med ==0, person_id, 2)
) %>% 
mutate(
    med= as.factor(med)
)

new_data$spline_term_0 <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_3 <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_6 <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))

new_data$med = as.factor(new_data$med)
new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

new_data <- new_data %>%
  mutate(
    med_label = ifelse(med == "1", "sema", "Met")
  )

p <- ggplot(new_data, aes(x = relative_time, y = fitted_values, color = med_label)) +
  geom_line(size = 1) +
  labs(
    title = "Fitted Trends for Body Weight Over Time",
    x = "Relative Time (Months since Treatment Start)",
    y = "Fitted Body Weight",
    color = "Med"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  ) +
  scale_color_manual(values = c("sema" = "blue", "Met" = "green"))

print(p)

return(coef_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.ae23a6f2-833c-4b48-a81f-34b5a419d081"),
    Prop_score_sema_met_controlled_covid_data_v0=Input(rid="ri.foundry.main.dataset.8b1c64a7-c082-47e8-bd45-d4246d387344")
)
sema_effect_model_controlled_covid <- function(Prop_score_sema_met_controlled_covid_data_v0) {
  library(dplyr)
  library(ggplot2)
  library(lme4)
  library(splines2)

  data <- prop_score_sema_met_controlled_covid_data %>% 
    filter(!is.na(avg_weight)) %>% 
    mutate(
      COVID_status = ifelse(
        med == 0 & COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date, "after_covid",
        ifelse(med == 1 & COVID_first_poslab_or_diagnosis_date <= earliest_semaglutide_date, "after_covid", "before_covid")
      ),
      COVID_status = factor(COVID_status, levels = c("before_covid", "after_covid"))
    )

  summary <- data %>% 
    mutate(med = ifelse(med == 0, "met", "sema"), avg_weight = as.numeric(avg_weight)) %>%
    group_by(med) %>%
    summarize(
      mean_weight = mean(avg_weight),
      median_weight = median(avg_weight),
      min_weight = min(avg_weight),
      max_weight = max(avg_weight)
    )
  print(summary)

  data$relative_time <- with(data, ifelse(
    med == 1 & !is.na(earliest_semaglutide_date),
    as.numeric((date - earliest_semaglutide_date) / 30),
    ifelse(med == 0 & !is.na(earliest_metformin_date),
           as.numeric((date - earliest_metformin_date) / 30), 
           NA)
  ))

  data <- data %>% filter(relative_time <= 12 & relative_time >= -12)
  data$relative_time <- as.numeric(data$relative_time)
  data$med <- as.factor(data$med)

  spline_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = range(data$relative_time))
  spline_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = range(data$relative_time))
  spline_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = range(data$relative_time))

  colnames(spline_0) <- paste0("spline_term_0_", seq_len(ncol(spline_0)))
  colnames(spline_3) <- paste0("spline_term_3_", seq_len(ncol(spline_3)))
  colnames(spline_6) <- paste0("spline_term_6_", seq_len(ncol(spline_6)))

  data <- cbind(data, spline_0, spline_3, spline_6)

  model <- lmer(avg_weight ~ COVID_status + med * relative_time + 
                  spline_term_0_1 + spline_term_0_2 +
                  spline_term_3_1 + spline_term_3_2 +
                  spline_term_6_1 + spline_term_6_2 +
                  (1 | person_id/subclass), 
                data = data)
  print(summary(model))

  coef_summary <- summary(model)$coefficients
  conf_intervals <- confint(model, level = 0.95, method = "Wald")
  matching_rows <- intersect(rownames(conf_intervals), rownames(coef_summary))
  coef_df <- data.frame(
    Coefficient = matching_rows,
    Estimate = coef_summary[matching_rows, 1],
    `CI Lower` = conf_intervals[matching_rows, 1],
    `CI Upper` = conf_intervals[matching_rows, 2]
  )

  new_data <- expand.grid(
    person_id = 1,
    subclass = unique(data$subclass)[1],
    relative_time = seq(-12, 12, by = 1),
    med = c(0, 1),
    COVID_status = c("before_covid", "after_covid")
  ) %>%
    mutate(
      person_id = ifelse(med == 0 & COVID_status == "before_covid", person_id,
                         ifelse(med == 0 & COVID_status == "after_covid", 2,
                                ifelse(med == 1 & COVID_status == "before_covid", 3, 4))),
      med = as.factor(med),
      COVID_status = factor(COVID_status, levels = c("before_covid", "after_covid"))
    )

  spline_0_new <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = range(new_data$relative_time))
  spline_3_new <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = range(new_data$relative_time))
  spline_6_new <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = range(new_data$relative_time))

  colnames(spline_0_new) <- paste0("spline_term_0_", seq_len(ncol(spline_0_new)))
  colnames(spline_3_new) <- paste0("spline_term_3_", seq_len(ncol(spline_3_new)))
  colnames(spline_6_new) <- paste0("spline_term_6_", seq_len(ncol(spline_6_new)))

  new_data <- cbind(new_data, spline_0_new, spline_3_new, spline_6_new)

  fixed_formula <- as.formula(
    paste("~ COVID_status + med * relative_time +",
          paste(grep("^spline_term_", names(new_data), value = TRUE), collapse = " + "))
  )

  X <- model.matrix(fixed_formula, data = new_data)
  betas <- fixef(model)
  vcov_matrix <- as.matrix(vcov(model))

  missing_cols <- setdiff(names(betas), colnames(X))
  if (length(missing_cols) > 0) {
    X <- cbind(X, matrix(0, nrow = nrow(X), ncol = length(missing_cols),
                         dimnames = list(NULL, missing_cols)))
  }
  X <- X[, names(betas), drop = FALSE]

  new_data$fitted_values <- as.numeric(X %*% betas)
  XV <- X %*% vcov_matrix
  pred_se <- sqrt(rowSums(XV * X))
  new_data$conf_low <- new_data$fitted_values - 1.96 * pred_se
  new_data$conf_high <- new_data$fitted_values + 1.96 * pred_se

  new_data <- new_data %>%
    mutate(med_label = ifelse(med == "1", "sema", "Met"))
  
  new_data_summary <- new_data %>%
  group_by(relative_time, med_label) %>%
  summarize(mean_fitted = mean(fitted_values, na.rm = TRUE),mean_conf_low = mean(conf_low, na.rm=T),mean_conf_high = mean(conf_high, na.rm=T), .groups = 'drop')

  p <- ggplot(new_data_summary, aes(x = relative_time, y = mean_fitted, color = med_label, fill = med_label)) +
    geom_line(size = 1.2) +
    geom_ribbon(aes(ymin = mean_conf_low, ymax = mean_conf_high), alpha = 0.2, color = NA) +
    labs(
      title = "Predicted Body Weight with 95% CI",
      x = "Relative Time (Months since Treatment Start)",
      y = "Fitted Body Weight",
      color = "Medication",
      fill = "Medication"
    ) +
    theme_minimal() +
    theme(
      legend.position = "top",
      legend.title = element_text(size = 10),
      legend.text = element_text(size = 9)
    ) +
    scale_color_manual(values = c("sema" = "blue", "Met" = "green")) +
    scale_fill_manual(values = c("sema" = "blue", "Met" = "green"))

  print(p)
  print(coef_df)
  return(new_data_summary)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.cca4ed05-78f0-45c1-848c-7b3263ca10d1"),
    prop_score_sema_met_female_hivN_data=Input(rid="ri.foundry.main.dataset.b2feedc7-35db-4b6c-9f7c-d0e028034d72")
)
sema_effect_model_female_hivN <- function(prop_score_sema_met_female_hivN_data) {
    library(dplyr)
    library(ggplot2)
    library(lme4)
    library(splines2)

# filter out sglt and met gropus
data <- prop_score_sema_met_female_hivN_data %>% filter(is.na(avg_weight)== F) %>% 
mutate(
    COVID_status = ifelse(
        med ==0 & COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date, "after_covid",
        ifelse(med ==1 & COVID_first_poslab_or_diagnosis_date <= earliest_semaglutide_date, "after_covid","before_covid")
    )
) %>% 
mutate(
    COVID_status = factor(COVID_status, levels = c("before_covid","after_covid"))
)

summary <- data %>% 
mutate(med = ifelse(med == 0,"met","sema"),
avg_weight = as.numeric(avg_weight)) %>% 
group_by(med) %>% 
summarize(
    mean_weight = mean(avg_weight),
    median_weight = median(avg_weight),
    min_weight = min(avg_weight),
    max_weight = max(avg_weight)
)
print(summary)

# Create relative time variable for both sglt and met groups
data$relative_time <- with(data, ifelse(med == 1 & !is.na(earliest_semaglutide_date),
                                        as.numeric((date - earliest_semaglutide_date) / 30),
                                 ifelse(med == 0 & !is.na(earliest_metformin_date),
                                        as.numeric((date - earliest_metformin_date) / 30), 
                                        NA))) 
                                        

# Select longitudinal data 12 months before the treatment started
data <- data %>% filter(relative_time <=12 & relative_time >=-12) # goes back to max 12 months ago

# Ensure  relative_time are correctly formatted
data$relative_time <- as.numeric(data$relative_time)
data$med <- as.factor(data$med)

# Create spline terms to test for changes in effect over time
# Capture changes at 3 and 6 months (3*30 and 6*30 days)
data$spline_term_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))

# Mixed-effects model to assess changes in body weight after medicine started
model <- lmer(avg_weight ~ 
                COVID_status + 
                med * relative_time  +  # Interaction between med and relative time
                spline_term_0 + 
                spline_term_3 +  # Spline term for change at 3 months
                spline_term_6 +  # Spline term for change at 6 months
                (1 | person_id/subclass),  # Random effects for person_id and subclass
              data = data)

# Print the model summary
print(summary(model))

# Extract coefficients and 95% CI
coef_summary <- summary(model)$coefficients

print(coef_summary)
print(rownames(coef_summary))
print(coef_summary[, 1])
# Calculate the 95% confidence intervals using confint()
conf_intervals <- confint(model, level = 0.95,method = "Wald")
print(conf_intervals[,1])
print(conf_intervals[,2])

# Combine coefficient estimates with their CI
coef_df <- data.frame(
  Coefficient = rownames(coef_summary),
  Estimate = coef_summary[, 1],
  `CI Lower` = conf_intervals[4:11, 1],
  `CI Upper` = conf_intervals[4:11, 2]
)

# Print fitted models
# Step 1: Create a new dataset for predictions
# Generate a sequence of relative times for plotting
new_data <- expand.grid(
  person_id = 1,  # Example: using one ID for illustration
  subclass = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1), # From -12 months to +12 months
  med = c(0,1),             # Both meds
  COVID_status = c("before_covid","after_covid")
) %>% 
mutate(
    person_id = ifelse(med ==0, person_id, 2)
) %>% 
mutate(
    med= as.factor(med),
    COVID_status = as.factor(COVID_status)
)

# Capture changes at 3 and 6 months (3*30 and 6*30 days)
new_data$spline_term_0 <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_3 <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_6 <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))

# Step 2: Predict the fitted values from the model
new_data$med = as.factor(new_data$med)
new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

# Step 3: Add categorical labels for clarity
new_data <- new_data %>%
  mutate(
    med_label = ifelse(med == "1", "Sema", "Met")
  )

# Step 4: Plot the results
p <- ggplot(new_data, aes(x = relative_time, y = fitted_values, color = med_label)) +
  geom_line(size = 1) +
  labs(
    title = "Fitted Trends for Body Weight Over Time (female * HIV-)",
    x = "Relative Time (Months since Treatment Start)",
    y = "Fitted Body Weight",
    color = "Med"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  ) +
  scale_color_manual(values = c("Sema" = "blue", "Met" = "green"))

# Print the exploratory picture
#p <- ggplot(data, aes(visit_start_date, avg_weight, col = factor(person_id))) + geom_line() + labs(x = "visit_start_date", y = "avg_weight", col = "person_id") + theme(legend.position = "none") + facet_wrap (~race_ethnicity+age_group)

print(p)

return(coef_df)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.c6948d23-95cf-4817-9149-0d9c82b09d39"),
    prop_score_sema_met_female_hivP_data=Input(rid="ri.foundry.main.dataset.86e58c66-db76-436b-8d58-9df7a1ff1515")
)
sema_effect_model_female_hivP <- function(prop_score_sema_met_female_hivP_data) {
    library(dplyr)
    library(ggplot2)
    library(lme4)
    library(splines2)

# filter out sglt and met gropus
data <- prop_score_sema_met_female_hivP_data %>% filter(is.na(avg_weight)== F) %>% 
mutate(
    COVID_status = ifelse(
        med ==0 & COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date, "after_covid",
        ifelse(med ==1 & COVID_first_poslab_or_diagnosis_date <= earliest_semaglutide_date, "after_covid","before_covid")
    )
) %>% 
mutate(
    COVID_status = factor(COVID_status, levels = c("before_covid","after_covid"))
)

summary <- data %>% 
mutate(med = ifelse(med == 0,"met","sema"),
avg_weight = as.numeric(avg_weight)) %>% 
group_by(med) %>% 
summarize(
    mean_weight = mean(avg_weight),
    median_weight = median(avg_weight),
    min_weight = min(avg_weight),
    max_weight = max(avg_weight)
)
print(summary)

# Create relative time variable for both sglt and met groups
data$relative_time <- with(data, ifelse(med == 1 & !is.na(earliest_semaglutide_date),
                                        as.numeric((date - earliest_semaglutide_date) / 30),
                                 ifelse(med == 0 & !is.na(earliest_metformin_date),
                                        as.numeric((date - earliest_metformin_date) / 30), 
                                        NA))) 
                                        

# Select longitudinal data 12 months before the treatment started
data <- data %>% filter(relative_time <=12 & relative_time >=-12) # goes back to max 12 months ago

# Ensure  relative_time are correctly formatted
data$relative_time <- as.numeric(data$relative_time)
data$med <- as.factor(data$med)

# Create spline terms to test for changes in effect over time
# Capture changes at 3 and 6 months (3*30 and 6*30 days)
data$spline_term_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))

# Mixed-effects model to assess changes in body weight after medicine started
model <- lmer(avg_weight ~ 
                COVID_status + 
                med * relative_time  +  # Interaction between med and relative time
                spline_term_0 + 
                spline_term_3 +  # Spline term for change at 3 months
                spline_term_6 +  # Spline term for change at 6 months
                (1 | person_id/subclass),  # Random effects for person_id and subclass
              data = data)

# Print the model summary
print(summary(model))

# Extract coefficients and 95% CI
coef_summary <- summary(model)$coefficients

print(coef_summary)
print(rownames(coef_summary))
print(coef_summary[, 1])
# Calculate the 95% confidence intervals using confint()
conf_intervals <- confint(model, level = 0.95,method = "Wald")
print(conf_intervals[,1])
print(conf_intervals[,2])

# Combine coefficient estimates with their CI
coef_df <- data.frame(
  Coefficient = rownames(coef_summary),
  Estimate = coef_summary[, 1],
  `CI Lower` = conf_intervals[4:11, 1],
  `CI Upper` = conf_intervals[4:11, 2]
)

# Print fitted models
# Step 1: Create a new dataset for predictions
# Generate a sequence of relative times for plotting
new_data <- expand.grid(
  person_id = 1,  # Example: using one ID for illustration
  subclass = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1), # From -12 months to +12 months
  med = c(0,1),             # Both meds
  COVID_status = c("before_covid","after_covid")
) %>% 
mutate(
    person_id = ifelse(med ==0, person_id, 2)
) %>% 
mutate(
    med= as.factor(med),
    COVID_status = as.factor(COVID_status)
)

# Capture changes at 3 and 6 months (3*30 and 6*30 days)
new_data$spline_term_0 <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_3 <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_6 <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))

# Step 2: Predict the fitted values from the model
new_data$med = as.factor(new_data$med)
new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

# Step 3: Add categorical labels for clarity
new_data <- new_data %>%
  mutate(
    med_label = ifelse(med == "1", "Sema", "Met")
  )

# Step 4: Plot the results
p <- ggplot(new_data, aes(x = relative_time, y = fitted_values, color = med_label)) +
  geom_line(size = 1) +
  labs(
    title = "Fitted Trends for Body Weight Over Time (female * HIV+)",
    x = "Relative Time (Months since Treatment Start)",
    y = "Fitted Body Weight",
    color = "Med"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  ) +
  scale_color_manual(values = c("Sema" = "blue", "Met" = "green"))

# Print the exploratory picture
#p <- ggplot(data, aes(visit_start_date, avg_weight, col = factor(person_id))) + geom_line() + labs(x = "visit_start_date", y = "avg_weight", col = "person_id") + theme(legend.position = "none") + facet_wrap (~race_ethnicity+age_group)

print(p)

return(coef_df)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.47c56231-7632-4cd7-934c-c4516c969476"),
    prop_score_sema_met_male_hivN_data=Input(rid="ri.foundry.main.dataset.4da9605a-2784-47f6-aa45-9ac6b823d1bb")
)
sema_effect_model_male_hivN <- function(prop_score_sema_met_male_hivN_data) {
    library(dplyr)
    library(ggplot2)
    library(lme4)
    library(splines2)

# filter out sglt and met gropus
data <- prop_score_sema_met_male_hivN_data %>% filter(is.na(avg_weight)== F) %>% 
mutate(
    COVID_status = ifelse(
        med ==0 & COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date, "after_covid",
        ifelse(med ==1 & COVID_first_poslab_or_diagnosis_date <= earliest_semaglutide_date, "after_covid","before_covid")
    )
) %>% 
mutate(
    COVID_status = factor(COVID_status, levels = c("before_covid","after_covid"))
)

summary <- data %>% 
mutate(med = ifelse(med == 0,"met","sema"),
avg_weight = as.numeric(avg_weight)) %>% 
group_by(med) %>% 
summarize(
    mean_weight = mean(avg_weight),
    median_weight = median(avg_weight),
    min_weight = min(avg_weight),
    max_weight = max(avg_weight)
)
print(summary)

# Create relative time variable for both sglt and met groups
data$relative_time <- with(data, ifelse(med == 1 & !is.na(earliest_semaglutide_date),
                                        as.numeric((date - earliest_semaglutide_date) / 30),
                                 ifelse(med == 0 & !is.na(earliest_metformin_date),
                                        as.numeric((date - earliest_metformin_date) / 30), 
                                        NA))) 
                                        

# Select longitudinal data 12 months before the treatment started
data <- data %>% filter(relative_time <=12 & relative_time >=-12) # goes back to max 12 months ago

# Ensure  relative_time are correctly formatted
data$relative_time <- as.numeric(data$relative_time)
data$med <- as.factor(data$med)

# Create spline terms to test for changes in effect over time
# Capture changes at 3 and 6 months (3*30 and 6*30 days)
data$spline_term_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))

# Mixed-effects model to assess changes in body weight after medicine started
model <- lmer(avg_weight ~ 
                COVID_status + 
                med * relative_time  +  # Interaction between med and relative time
                spline_term_0 + 
                spline_term_3 +  # Spline term for change at 3 months
                spline_term_6 +  # Spline term for change at 6 months
                (1 | person_id/subclass),  # Random effects for person_id and subclass
              data = data)

# Print the model summary
print(summary(model))

# Extract coefficients and 95% CI
coef_summary <- summary(model)$coefficients

print(coef_summary)
print(rownames(coef_summary))
print(coef_summary[, 1])
# Calculate the 95% confidence intervals using confint()
conf_intervals <- confint(model, level = 0.95,method = "Wald")
print(conf_intervals[,1])
print(conf_intervals[,2])

# Combine coefficient estimates with their CI
coef_df <- data.frame(
  Coefficient = rownames(coef_summary),
  Estimate = coef_summary[, 1],
  `CI Lower` = conf_intervals[4:11, 1],
  `CI Upper` = conf_intervals[4:11, 2]
)

# Print fitted models
# Step 1: Create a new dataset for predictions
# Generate a sequence of relative times for plotting
new_data <- expand.grid(
  person_id = 1,  # Example: using one ID for illustration
  subclass = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1), # From -12 months to +12 months
  med = c(0,1),             # Both meds
  COVID_status = c("before_covid","after_covid")
) %>% 
mutate(
    person_id = ifelse(med ==0, person_id, 2)
) %>% 
mutate(
    med= as.factor(med),
    COVID_status = as.factor(COVID_status)
)

# Capture changes at 3 and 6 months (3*30 and 6*30 days)
new_data$spline_term_0 <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_3 <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_6 <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))

# Step 2: Predict the fitted values from the model
new_data$med = as.factor(new_data$med)
new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

# Step 3: Add categorical labels for clarity
new_data <- new_data %>%
  mutate(
    med_label = ifelse(med == "1", "Sema", "Met")
  )

# Step 4: Plot the results
p <- ggplot(new_data, aes(x = relative_time, y = fitted_values, color = med_label)) +
  geom_line(size = 1) +
  labs(
    title = "Fitted Trends for Body Weight Over Time (male * HIV-)",
    x = "Relative Time (Months since Treatment Start)",
    y = "Fitted Body Weight",
    color = "Med"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  ) +
  scale_color_manual(values = c("Sema" = "blue", "Met" = "green"))

# Print the exploratory picture
#p <- ggplot(data, aes(visit_start_date, avg_weight, col = factor(person_id))) + geom_line() + labs(x = "visit_start_date", y = "avg_weight", col = "person_id") + theme(legend.position = "none") + facet_wrap (~race_ethnicity+age_group)

print(p)

return(coef_df)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.8809a194-d6f1-45f4-b138-15f1ac0f5b53"),
    prop_score_sema_met_male_hivP_data=Input(rid="ri.foundry.main.dataset.12d44a1d-5e1d-499c-856a-c208de4a30db")
)
sema_effect_model_male_hivP <- function(prop_score_sema_met_male_hivP_data) {
    library(dplyr)
    library(ggplot2)
    library(lme4)
    library(splines2)

# filter out sglt and met gropus
data <- prop_score_sema_met_male_hivP_data %>% filter(is.na(avg_weight)== F) %>% 
mutate(
    COVID_status = ifelse(
        med ==0 & COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date, "after_covid",
        ifelse(med ==1 & COVID_first_poslab_or_diagnosis_date <= earliest_semaglutide_date, "after_covid","before_covid")
    )
) %>% 
mutate(
    COVID_status = factor(COVID_status, levels = c("before_covid","after_covid"))
)

summary <- data %>% 
mutate(med = ifelse(med == 0,"met","sema"),
avg_weight = as.numeric(avg_weight)) %>% 
group_by(med) %>% 
summarize(
    mean_weight = mean(avg_weight),
    median_weight = median(avg_weight),
    min_weight = min(avg_weight),
    max_weight = max(avg_weight)
)
print(summary)

# Create relative time variable for both sglt and met groups
data$relative_time <- with(data, ifelse(med == 1 & !is.na(earliest_semaglutide_date),
                                        as.numeric((date - earliest_semaglutide_date) / 30),
                                 ifelse(med == 0 & !is.na(earliest_metformin_date),
                                        as.numeric((date - earliest_metformin_date) / 30), 
                                        NA))) 
                                        

# Select longitudinal data 12 months before the treatment started
data <- data %>% filter(relative_time <=12 & relative_time >=-12) # goes back to max 12 months ago

# Ensure  relative_time are correctly formatted
data$relative_time <- as.numeric(data$relative_time)
data$med <- as.factor(data$med)

# Create spline terms to test for changes in effect over time
# Capture changes at 3 and 6 months (3*30 and 6*30 days)
data$spline_term_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))

# Mixed-effects model to assess changes in body weight after medicine started
model <- lmer(avg_weight ~ 
                COVID_status + 
                med * relative_time  +  # Interaction between med and relative time
                spline_term_0 + 
                spline_term_3 +  # Spline term for change at 3 months
                spline_term_6 +  # Spline term for change at 6 months
                (1 | person_id/subclass),  # Random effects for person_id and subclass
              data = data)

# Print the model summary
print(summary(model))

# Extract coefficients and 95% CI
coef_summary <- summary(model)$coefficients

print(coef_summary)
print(rownames(coef_summary))
print(coef_summary[, 1])
# Calculate the 95% confidence intervals using confint()
conf_intervals <- confint(model, level = 0.95,method = "Wald")
print(conf_intervals[,1])
print(conf_intervals[,2])

# Combine coefficient estimates with their CI
coef_df <- data.frame(
  Coefficient = rownames(coef_summary),
  Estimate = coef_summary[, 1],
  `CI Lower` = conf_intervals[4:11, 1],
  `CI Upper` = conf_intervals[4:11, 2]
)

# Print fitted models
# Step 1: Create a new dataset for predictions
# Generate a sequence of relative times for plotting
new_data <- expand.grid(
  person_id = 1,  # Example: using one ID for illustration
  subclass = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1), # From -12 months to +12 months
  med = c(0,1),             # Both meds
  COVID_status = c("before_covid","after_covid")
) %>% 
mutate(
    person_id = ifelse(med ==0, person_id, 2)
) %>% 
mutate(
    med= as.factor(med),
    COVID_status = as.factor(COVID_status)
)

# Capture changes at 3 and 6 months (3*30 and 6*30 days)
new_data$spline_term_0 <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_3 <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_6 <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))

# Step 2: Predict the fitted values from the model
new_data$med = as.factor(new_data$med)
new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

# Step 3: Add categorical labels for clarity
new_data <- new_data %>%
  mutate(
    med_label = ifelse(med == "1", "Sema", "Met")
  )

# Step 4: Plot the results
p <- ggplot(new_data, aes(x = relative_time, y = fitted_values, color = med_label)) +
  geom_line(size = 1) +
  labs(
    title = "Fitted Trends for Body Weight Over Time (male * HIV+)",
    x = "Relative Time (Months since Treatment Start)",
    y = "Fitted Body Weight",
    color = "Med"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  ) +
  scale_color_manual(values = c("Sema" = "blue", "Met" = "green"))

# Print the exploratory picture
#p <- ggplot(data, aes(visit_start_date, avg_weight, col = factor(person_id))) + geom_line() + labs(x = "visit_start_date", y = "avg_weight", col = "person_id") + theme(legend.position = "none") + facet_wrap (~race_ethnicity+age_group)

print(p)

return(coef_df)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.0c2e504a-e81e-40f4-ad88-44ba7db0aa9a"),
    Sema_nr=Input(rid="ri.foundry.main.dataset.00d4f203-f402-4e75-8960-dd5110faaa99"),
    sema_joined_data=Input(rid="ri.foundry.main.dataset.25156821-e976-460b-b326-f65a62a5e68d")
)
sema_responder_flag <- function(Sema_nr, sema_joined_data) {
  library(dplyr)
  library(tidyr)
  
  joined <- sema_joined_data
  med_data <- Sema_nr %>% mutate(start_date = earliest_semaglutide_date)

  compute_response <- function(df, months) {
    target_day <- months * 30.44
    response_df <- df %>%
      filter(between(days_from_start, -365, 365)) %>%
      group_by(person_id) %>%
      summarise(
        before_weight = avg_weight[which.max(date[days_from_start <= 0])],
        after_weight = avg_weight[which.min(abs(days_from_start - target_day))],
        .groups = "drop"
      ) %>%
      mutate(
        !!paste0("month", months, "_responder") := (after_weight - before_weight)/before_weight * 100 <= -5
      ) %>%
      select(person_id, ends_with("_responder"))
    
    return(response_df)
  }

  responses <- list(
    compute_response(joined, 3),
    compute_response(joined, 6),
    compute_response(joined, 12)
  )

  full_flags <- Reduce(function(x, y) full_join(x, y, by = "person_id"), responses)

  return(med_data %>% left_join(full_flags, by = "person_id"))
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.ab91138a-46a4-42ae-92de-f797d7a5db78"),
    sema_responder_predict_flag=Input(rid="ri.foundry.main.dataset.cd860d36-2cd3-43a2-812e-05aa361b9d06")
)
sema_responder_model12 <- function(sema_responder_predict_flag) {
  library(tidyr)
  library(dplyr)
  library(forcats)
  
  sema_responder_predict_flag <- sema_responder_predict_flag %>%
    mutate(month12_nonresponder = ifelse(month12_responder == TRUE, 0, 1)) %>% 
    filter(sex %in% c("FEMALE", "MALE"), race_ethnicity !="Unknown") %>% 
    mutate(
        race_ethnicity = fct_relevel(race_ethnicity, "White Non-Hispanic"),
        CCI_cat = case_when(
            MAX_CCI >=1 & MAX_CCI <=2 ~ '1-2', 
            MAX_CCI >=3 & MAX_CCI <=5 ~ '3-5', 
            MAX_CCI > 5 ~ '>5',
            TRUE ~ '0'
        )
    ) %>% 
    mutate(
        CCI_cat = fct_relevel(CCI_cat, "0")
    )
  
  model <- glm(
    month12_nonresponder ~ sex + current_age + race_ethnicity + CCI_cat + ANY_HIV,
    data = sema_responder_predict_flag,
    family = binomial(link = "logit")
  )
  
  or <- exp(coef(model))
  ci <- exp(confint(model))
  print(or)
  print(ci)
  odds_ratio_df <- data.frame(
    term = names(or),
    OR = round(or, 3),
    CI_lower = round(ci[, 1], 3),
    CI_upper = round(ci[, 2], 3),
    row.names = NULL
  )
  
  return(odds_ratio_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.7d2936fc-6c78-4ae1-bcc8-90436b3ebc50"),
    sema_responder_predict_flag=Input(rid="ri.foundry.main.dataset.cd860d36-2cd3-43a2-812e-05aa361b9d06")
)
sema_responder_model3 <- function(sema_responder_predict_flag) {
  library(tidyr)
  library(dplyr)
  library(forcats)
  
  sema_responder_predict_flag <- sema_responder_predict_flag %>%
    mutate(month3_nonresponder = ifelse(month3_responder == TRUE, 0, 1)) %>% 
    filter(sex %in% c("FEMALE", "MALE"), race_ethnicity !="Unknown") %>% 
    mutate(
        race_ethnicity = fct_relevel(race_ethnicity, "White Non-Hispanic"),
        CCI_cat = case_when(
            MAX_CCI >=1 & MAX_CCI <=2 ~ '1-2', 
            MAX_CCI >=3 & MAX_CCI <=5 ~ '3-5', 
            MAX_CCI > 5 ~ '>5',
            TRUE ~ '0'
        )
    ) %>% 
    mutate(
        CCI_cat = fct_relevel(CCI_cat, "0")
    )
  
  
  model <- glm(
    month3_nonresponder ~ sex + current_age + race_ethnicity + CCI_cat + ANY_HIV,
    data = sema_responder_predict_flag,
    family = binomial(link = "logit")
  )
  
  or <- exp(coef(model))
  ci <- exp(confint(model))
  print(or)
  print(ci)
  odds_ratio_df <- data.frame(
    term = names(or),
    OR = round(or, 3),
    CI_lower = round(ci[, 1], 3),
    CI_upper = round(ci[, 2], 3),
    row.names = NULL
  )
  
  return(odds_ratio_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.dbb23371-80fc-4623-b6e0-e38470b4680d"),
    sema_responder_predict_flag=Input(rid="ri.foundry.main.dataset.cd860d36-2cd3-43a2-812e-05aa361b9d06")
)
sema_responder_model6 <- function(sema_responder_predict_flag) {
  library(tidyr)
  library(dplyr)
  library(forcats)
  
  sema_responder_predict_flag <- sema_responder_predict_flag %>%
    mutate(month6_nonresponder = ifelse(month6_responder == TRUE, 0, 1)) %>% 
    filter(sex %in% c("FEMALE", "MALE"), race_ethnicity !="Unknown") %>% 
    mutate(
        race_ethnicity = fct_relevel(race_ethnicity, "White Non-Hispanic"),
        CCI_cat = case_when(
            MAX_CCI >=1 & MAX_CCI <=2 ~ '1-2', 
            MAX_CCI >=3 & MAX_CCI <=5 ~ '3-5', 
            MAX_CCI > 5 ~ '>5',
            TRUE ~ '0'
        )
    ) %>% 
    mutate(
        CCI_cat = fct_relevel(CCI_cat, "0")
    )
  
  model <- glm(
    month6_nonresponder ~ sex + current_age + race_ethnicity + CCI_cat + ANY_HIV,
    data = sema_responder_predict_flag,
    family = binomial(link = "logit")
  )
  
  or <- exp(coef(model))
  ci <- exp(confint(model))
  print(or)
  print(ci)
  odds_ratio_df <- data.frame(
    term = names(or),
    OR = round(or, 3),
    CI_lower = round(ci[, 1], 3),
    CI_upper = round(ci[, 2], 3),
    row.names = NULL
  )
  
  return(odds_ratio_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.cd860d36-2cd3-43a2-812e-05aa361b9d06"),
    Sema_nr=Input(rid="ri.foundry.main.dataset.00d4f203-f402-4e75-8960-dd5110faaa99"),
    sema_joined_data=Input(rid="ri.foundry.main.dataset.25156821-e976-460b-b326-f65a62a5e68d")
)
sema_responder_predict_flag <- function(Sema_nr, sema_joined_data) {
  library(dplyr)
  library(tidyr)

  joined <- sema_joined_data
  med_data <- Sema_nr %>% mutate(start_date = earliest_semaglutide_date)

  compute_response_window <- function(df, months) {
    max_day <- months * 30.44
    df %>%
      filter(days_from_start >= 0, days_from_start <= max_day) %>%
      group_by(person_id) %>%
      summarise(
        min_weight = min(avg_weight[days_from_start <= max_day], na.rm = TRUE),
        last_weight = avg_weight[which.min(abs(days_from_start - 0))],
        .groups = "drop"
      ) %>%
      mutate(
        !!paste0("month", months, "_responder") :=
          (last_weight - min_weight) / last_weight >= 0.05
      ) %>%
      select(person_id, ends_with("_responder"))
  }

  responses <- list(
    compute_response_window(joined, 3),
    compute_response_window(joined, 6),
    compute_response_window(joined, 12)
  )

  full_flags <- Reduce(function(x, y) full_join(x, y, by = "person_id"), responses)

  result <- med_data %>% left_join(full_flags, by = "person_id")
  return(result)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.ae093375-89bd-4596-82c3-2814339c03b2"),
    prop_score_sema_tir_controlled_covid_hivN_data=Input(rid="ri.foundry.main.dataset.5c1336b5-670b-4c7e-a394-7044ba5a2f7a")
)
sema_tir_effect_model_controlled_covid_hivN <- function(prop_score_sema_tir_controlled_covid_hivN_data) {
  library(dplyr)
  library(ggplot2)
  library(lme4)
  library(splines2)

  data <- prop_score_sema_tir_controlled_covid_hivN_data %>% 
    filter(!is.na(avg_weight)) %>% 
    mutate(
      COVID_status = ifelse(
        med == 0 & COVID_first_poslab_or_diagnosis_date <= earliest_semaglutide_date & is.na(COVID_first_poslab_or_diagnosis_date) == F, "after_covid",
        ifelse(med == 1 & COVID_first_poslab_or_diagnosis_date <= earliest_tirzepatide_date & is.na(COVID_first_poslab_or_diagnosis_date) == F, "after_covid", "before_covid")
      ),
      COVID_status = factor(COVID_status, levels = c("before_covid", "after_covid"))
    )

  summary <- data %>% 
    mutate(med = ifelse(med == 0, "sema", "tir"), avg_weight = as.numeric(avg_weight)) %>%
    group_by(med) %>%
    summarize(
      mean_weight = mean(avg_weight),
      median_weight = median(avg_weight),
      min_weight = min(avg_weight),
      max_weight = max(avg_weight)
    )
  print(summary)

  data$relative_time <- with(data, ifelse(
    med == 1 & !is.na(earliest_tirzepatide_date),
    as.numeric((date - earliest_tirzepatide_date) / 30),
    ifelse(med == 0 & !is.na(earliest_semaglutide_date),
           as.numeric((date - earliest_semaglutide_date) / 30), 
           NA)
  ))

  data <- data %>% filter(relative_time <= 12 & relative_time >= -12)
  data$relative_time <- as.numeric(data$relative_time)
  data$med <- as.factor(data$med)

  #spline_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = range(data$relative_time))
  #spline_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = range(data$relative_time))
  #spline_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = range(data$relative_time))

  #colnames(spline_0) <- paste0("spline_term_0_", seq_len(ncol(spline_0)))
  #colnames(spline_3) <- paste0("spline_term_3_", seq_len(ncol(spline_3)))
  #colnames(spline_6) <- paste0("spline_term_6_", seq_len(ncol(spline_6)))

  #data <- cbind(data, spline_0, spline_3, spline_6)
   #interaction_terms <- paste0("med:", spline_terms)
 #model_formula <- as.formula(
  #paste0(
   # "avg_weight ~ relative_time + med + ",
   # paste(spline_terms, collapse = " + "), " + ",
   # paste(interaction_terms, collapse = " + "),
   # " + (1 | person_id/subclass)"
  #)
 #)
data <- data %>%
  mutate(
    seg_0 = pmax(0, pmin(relative_time, 3)) * (relative_time > 0),  
    seg_3 = pmax(0, pmin(relative_time - 3, 3)) * (relative_time > 3), 
    seg_6 = pmax(0, relative_time - 6)
  )

  model_formula <- avg_weight ~ COVID_status + relative_time + med +
  seg_0 + seg_3 + seg_6 +
  med * seg_0 + med * seg_3 + med * seg_6 +
  (1 | person_id/subclass)

 model <- lmer(model_formula, data = data)

 # model <- lmer(avg_weight ~ COVID_status + med * relative_time + 
 #                 spline_term_0_1 + spline_term_0_2 +
 #                 spline_term_3_1 + spline_term_3_2 +
 #                 spline_term_6_1 + spline_term_6_2 +
 #                 (1 | person_id/subclass), 
 #               data = data)
  print(summary(model))

  coef_summary <- summary(model)$coefficients
  conf_intervals <- confint(model, level = 0.95, method = "Wald")
  matching_rows <- intersect(rownames(conf_intervals), rownames(coef_summary))
  coef_df <- data.frame(
    Coefficient = matching_rows,
    Estimate = coef_summary[matching_rows, 1],
    `CI Lower` = conf_intervals[matching_rows, 1],
    `CI Upper` = conf_intervals[matching_rows, 2]
  )
 
  new_data <- expand.grid(
    person_id = 1,
    subclass = unique(data$subclass)[1],
    relative_time = seq(-12, 12, by = 1),
    med = c(0, 1),
    COVID_status = c("before_covid", "after_covid")
  ) %>%
    mutate(
      person_id = ifelse(med==0,1,2),
      med = as.factor(med),
      COVID_status = as.factor(COVID_status),
    
    seg_0 = pmax(0, pmin(relative_time, 3)) * (relative_time > 0),
    seg_3 = pmax(0, pmin(relative_time - 3, 3)) * (relative_time > 3),
    seg_6 = pmax(0, relative_time - 6)
  )

  
X <- model.matrix(~ COVID_status + relative_time + med +
                    seg_0 + seg_3 + seg_6 +
                    med * seg_0 +  med * seg_3 + med * seg_6,
                  data = new_data)

betas <- fixef(model)
vcov_matrix <- as.matrix(vcov(model))

missing_cols <- setdiff(names(betas), colnames(X))
if (length(missing_cols) > 0) {
  X <- cbind(X, matrix(0, nrow = nrow(X), ncol = length(missing_cols),
                       dimnames = list(NULL, missing_cols)))
}
X <- X[, names(betas), drop = FALSE]

new_data$fitted_values <- as.numeric(X %*% betas)
XV <- X %*% vcov_matrix
pred_se <- sqrt(rowSums(XV * X))
new_data$conf_low <- new_data$fitted_values - 1.96 * pred_se
new_data$conf_high <- new_data$fitted_values + 1.96 * pred_se

  new_data <- new_data %>%
    mutate(med_label = ifelse(med == "1", "tir", "sema"))
  
  new_data_summary <- new_data %>%
  group_by(relative_time, med_label) %>%
  summarize(mean_fitted = mean(fitted_values, na.rm = TRUE),mean_conf_low = mean(conf_low, na.rm=T),mean_conf_high = mean(conf_high, na.rm=T), .groups = 'drop')

  p <- ggplot(new_data_summary, aes(x = relative_time, y = mean_fitted, color = med_label, fill = med_label)) +
    geom_line(size = 1.2) +
    geom_ribbon(aes(ymin = mean_conf_low, ymax = mean_conf_high), alpha = 0.2, color = NA) +
    labs(
      title = "Predicted Body Weight with 95% CI",
      x = "Relative Time (Months since Treatment Start)",
      y = "Fitted Body Weight",
      color = "Medication",
      fill = "Medication"
    ) +
    theme_minimal() +
    theme(
      legend.position = "top",
      legend.title = element_text(size = 10),
      legend.text = element_text(size = 9)
    ) +
    scale_color_manual(values = c("tir" = "blue", "sema" = "green")) +
    scale_fill_manual(values = c("tir" = "blue", "sema" = "green"))

  print(p)
  print(coef_df)
  return(coef_df)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.c9fbade2-629d-4e48-8ef2-04389ae3e50b"),
    prop_score_sema_tir_controlled_covid_hivP_data=Input(rid="ri.foundry.main.dataset.81a3df82-28b8-4a56-ad17-e3763c94caad")
)
sema_tir_effect_model_controlled_covid_hivP <- function(prop_score_sema_tir_controlled_covid_hivP_data) {
  library(dplyr)
  library(ggplot2)
  library(lme4)
  library(splines2)

  data <- prop_score_sema_tir_controlled_covid_hivP_data %>% 
    filter(!is.na(avg_weight)) %>% 
    mutate(
      COVID_status = ifelse(
        med == 0 & COVID_first_poslab_or_diagnosis_date <= earliest_semaglutide_date & is.na(COVID_first_poslab_or_diagnosis_date) == F, "after_covid",
        ifelse(med == 1 & COVID_first_poslab_or_diagnosis_date <= earliest_tirzepatide_date & is.na(COVID_first_poslab_or_diagnosis_date) == F, "after_covid", "before_covid")
      ),
      COVID_status = factor(COVID_status, levels = c("before_covid", "after_covid"))
    )

  summary <- data %>% 
    mutate(med = ifelse(med == 0, "sema", "tir"), avg_weight = as.numeric(avg_weight)) %>%
    group_by(med) %>%
    summarize(
      mean_weight = mean(avg_weight),
      median_weight = median(avg_weight),
      min_weight = min(avg_weight),
      max_weight = max(avg_weight)
    )
  print(summary)

  data$relative_time <- with(data, ifelse(
    med == 1 & !is.na(earliest_tirzepatide_date),
    as.numeric((date - earliest_tirzepatide_date) / 30),
    ifelse(med == 0 & !is.na(earliest_semaglutide_date),
           as.numeric((date - earliest_semaglutide_date) / 30), 
           NA)
  ))

  data <- data %>% filter(relative_time <= 12 & relative_time >= -12)
  data$relative_time <- as.numeric(data$relative_time)
  data$med <- as.factor(data$med)

  #spline_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = range(data$relative_time))
  #spline_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = range(data$relative_time))
  #spline_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = range(data$relative_time))

  #colnames(spline_0) <- paste0("spline_term_0_", seq_len(ncol(spline_0)))
  #colnames(spline_3) <- paste0("spline_term_3_", seq_len(ncol(spline_3)))
  #colnames(spline_6) <- paste0("spline_term_6_", seq_len(ncol(spline_6)))

  #data <- cbind(data, spline_0, spline_3, spline_6)
   #interaction_terms <- paste0("med:", spline_terms)
 #model_formula <- as.formula(
  #paste0(
   # "avg_weight ~ relative_time + med + ",
   # paste(spline_terms, collapse = " + "), " + ",
   # paste(interaction_terms, collapse = " + "),
   # " + (1 | person_id/subclass)"
  #)
 #)
data <- data %>%
  mutate(
    seg_0 = pmax(0, pmin(relative_time, 3)) * (relative_time > 0),  
    seg_3 = pmax(0, pmin(relative_time - 3, 3)) * (relative_time > 3), 
    seg_6 = pmax(0, relative_time - 6)
  )

  model_formula <- avg_weight ~ COVID_status + relative_time + med +
  seg_0 + seg_3 + seg_6 +
  med * seg_0 + med * seg_3 + med * seg_6 +
  (1 | person_id/subclass)

 model <- lmer(model_formula, data = data)

 # model <- lmer(avg_weight ~ COVID_status + med * relative_time + 
 #                 spline_term_0_1 + spline_term_0_2 +
 #                 spline_term_3_1 + spline_term_3_2 +
 #                 spline_term_6_1 + spline_term_6_2 +
 #                 (1 | person_id/subclass), 
 #               data = data)
  print(summary(model))

  coef_summary <- summary(model)$coefficients
  conf_intervals <- confint(model, level = 0.95, method = "Wald")
  matching_rows <- intersect(rownames(conf_intervals), rownames(coef_summary))
  coef_df <- data.frame(
    Coefficient = matching_rows,
    Estimate = coef_summary[matching_rows, 1],
    `CI Lower` = conf_intervals[matching_rows, 1],
    `CI Upper` = conf_intervals[matching_rows, 2]
  )
 
  new_data <- expand.grid(
    person_id = 1,
    subclass = unique(data$subclass)[1],
    relative_time = seq(-12, 12, by = 1),
    med = c(0, 1),
    COVID_status = c("before_covid", "after_covid")
  ) %>%
    mutate(
      person_id = ifelse(med==0,1,2),
      med = as.factor(med),
      COVID_status = as.factor(COVID_status),
    
    seg_0 = pmax(0, pmin(relative_time, 3)) * (relative_time > 0),
    seg_3 = pmax(0, pmin(relative_time - 3, 3)) * (relative_time > 3),
    seg_6 = pmax(0, relative_time - 6)
  )

  
X <- model.matrix(~ COVID_status + relative_time + med +
                    seg_0 + seg_3 + seg_6 +
                    med * seg_0 +  med * seg_3 + med * seg_6,
                  data = new_data)

betas <- fixef(model)
vcov_matrix <- as.matrix(vcov(model))

missing_cols <- setdiff(names(betas), colnames(X))
if (length(missing_cols) > 0) {
  X <- cbind(X, matrix(0, nrow = nrow(X), ncol = length(missing_cols),
                       dimnames = list(NULL, missing_cols)))
}
X <- X[, names(betas), drop = FALSE]

new_data$fitted_values <- as.numeric(X %*% betas)
XV <- X %*% vcov_matrix
pred_se <- sqrt(rowSums(XV * X))
new_data$conf_low <- new_data$fitted_values - 1.96 * pred_se
new_data$conf_high <- new_data$fitted_values + 1.96 * pred_se

  new_data <- new_data %>%
    mutate(med_label = ifelse(med == "1", "tir", "sema"))
  
  new_data_summary <- new_data %>%
  group_by(relative_time, med_label) %>%
  summarize(mean_fitted = mean(fitted_values, na.rm = TRUE),mean_conf_low = mean(conf_low, na.rm=T),mean_conf_high = mean(conf_high, na.rm=T), .groups = 'drop')

  p <- ggplot(new_data_summary, aes(x = relative_time, y = mean_fitted, color = med_label, fill = med_label)) +
    geom_line(size = 1.2) +
    geom_ribbon(aes(ymin = mean_conf_low, ymax = mean_conf_high), alpha = 0.2, color = NA) +
    labs(
      title = "Predicted Body Weight with 95% CI",
      x = "Relative Time (Months since Treatment Start)",
      y = "Fitted Body Weight",
      color = "Medication",
      fill = "Medication"
    ) +
    theme_minimal() +
    theme(
      legend.position = "top",
      legend.title = element_text(size = 10),
      legend.text = element_text(size = 9)
    ) +
    scale_color_manual(values = c("tir" = "blue", "sema" = "green")) +
    scale_fill_manual(values = c("tir" = "blue", "sema" = "green"))

  print(p)
  print(coef_df)
  return(coef_df)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.9ccc87c9-94f2-4a39-8851-97252348370d"),
    Prop_score_sema_met_controlled_covid_data_v0=Input(rid="ri.foundry.main.dataset.8b1c64a7-c082-47e8-bd45-d4246d387344")
)
sena_effect_model_stratified_after_covid <- function(Prop_score_sema_met_controlled_covid_data_v0) {
      library(dplyr)
    library(ggplot2)
    library(lme4)
    library(splines2)

data <- prop_score_sema_met_controlled_covid_data %>% filter(is.na(avg_weight)== F) %>% 
mutate(
    COVID_status = ifelse(
        med ==0 & COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date, "after_covid",
        ifelse(med ==1 & COVID_first_poslab_or_diagnosis_date <= earliest_semaglutide_date, "after_covid","before_covid")
    )
) %>% 
filter(
    COVID_status == "after_covid"
)

summary <- data %>% 
mutate(med = ifelse(med == 0,"met","sema"),
avg_weight = as.numeric(avg_weight)) %>% 
group_by(med) %>% 
summarize(
    mean_weight = mean(avg_weight),
    median_weight = median(avg_weight),
    min_weight = min(avg_weight),
    max_weight = max(avg_weight)
)
print(summary)

data$relative_time <- with(data, ifelse(med == 1 & !is.na(earliest_semaglutide_date),
                                        as.numeric((date - earliest_semaglutide_date) / 30),
                                 ifelse(med == 0 & !is.na(earliest_metformin_date),
                                        as.numeric((date - earliest_metformin_date) / 30), 
                                        NA))) 
                                        

data <- data %>% filter(relative_time <=12 & relative_time >=-12) # goes back to max 12 months ago

data$relative_time <- as.numeric(data$relative_time)
data$med <- as.factor(data$med)

data$spline_term_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))

model <- lmer(avg_weight ~ 
                med * relative_time  +  # Interaction between med and relative time
                spline_term_0 + 
                spline_term_3 +  # Spline term for change at 3 months
                spline_term_6 +  # Spline term for change at 6 months
                (1 | person_id/subclass),  # Random effects for person_id and subclass
              data = data)

print(summary(model))

coef_summary <- summary(model)$coefficients

print(coef_summary)
print(rownames(coef_summary))
print(coef_summary[, 1])
conf_intervals <- confint(model, level = 0.95,method = "Wald")
print(conf_intervals[,1])
print(conf_intervals[,2])

coef_df <- data.frame(
  Coefficient = rownames(coef_summary),
  Estimate = coef_summary[, 1],
  `CI Lower` = conf_intervals[4:10, 1],
  `CI Upper` = conf_intervals[4:10, 2]
)

new_data <- expand.grid(
  person_id = 1, 
  subclass = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1), 
  med = c(0,1) 
) %>% 
mutate(
    person_id = ifelse(med ==0,1,2)
) %>% 
mutate(
    med= as.factor(med))

new_data$spline_term_0 <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_3 <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_6 <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))

new_data$med = as.factor(new_data$med)
new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

new_data <- new_data %>%
  mutate(
    med_label = ifelse(med == "1", "sema", "Met")
  )

new_data_summary <- new_data %>%
  group_by(relative_time, med_label) %>%
  summarize(mean_fitted = mean(fitted_values, na.rm = TRUE), .groups = 'drop')

p <- ggplot(new_data_summary, aes(x = relative_time, y = mean_fitted, color = med_label)) +
  geom_line(size = 1.2) +
  labs(
    title = "Smoothed Fitted Trends for Body Weight Over Time",
    x = "Relative Time (Months since Treatment Start)",
    y = "Fitted Body Weight",
    color = "Med"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  ) +
  scale_color_manual(values = c("sema" = "blue", "Met" = "green"))

print(p)

return(coef_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.9eb79c21-707c-464e-af83-8d6bb1d0bff3"),
    Prop_score_sema_met_controlled_covid_data_v0=Input(rid="ri.foundry.main.dataset.8b1c64a7-c082-47e8-bd45-d4246d387344")
)
sena_effect_model_stratified_before_covid <- function(Prop_score_sema_met_controlled_covid_data_v0) {
      library(dplyr)
    library(ggplot2)
    library(lme4)
    library(splines2)

data <- prop_score_sema_met_controlled_covid_data %>% filter(is.na(avg_weight)== F) %>% 
mutate(
    COVID_status = ifelse(
        med ==0 & COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date, "after_covid",
        ifelse(med ==1 & COVID_first_poslab_or_diagnosis_date <= earliest_semaglutide_date, "after_covid","before_covid")
    )
) %>% 
filter(
    COVID_status == "before_covid"
)

summary <- data %>% 
mutate(med = ifelse(med == 0,"met","sema"),
avg_weight = as.numeric(avg_weight)) %>% 
group_by(med) %>% 
summarize(
    mean_weight = mean(avg_weight),
    median_weight = median(avg_weight),
    min_weight = min(avg_weight),
    max_weight = max(avg_weight)
)
print(summary)

data$relative_time <- with(data, ifelse(med == 1 & !is.na(earliest_semaglutide_date),
                                        as.numeric((date - earliest_semaglutide_date) / 30),
                                 ifelse(med == 0 & !is.na(earliest_metformin_date),
                                        as.numeric((date - earliest_metformin_date) / 30), 
                                        NA))) 
                                        

data <- data %>% filter(relative_time <=12 & relative_time >=-12) # goes back to max 12 months ago

data$relative_time <- as.numeric(data$relative_time)
data$med <- as.factor(data$med)

data$spline_term_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))

model <- lmer(avg_weight ~ 
                med * relative_time  +  
                spline_term_0 + 
                spline_term_3 +  
                spline_term_6 +  
                (1 | person_id/subclass),  # Random effects for person_id and subclass
              data = data)

print(summary(model))

coef_summary <- summary(model)$coefficients

print(coef_summary)
print(rownames(coef_summary))
print(coef_summary[, 1])
conf_intervals <- confint(model, level = 0.95,method = "Wald")
print(conf_intervals[,1])
print(conf_intervals[,2])

coef_df <- data.frame(
  Coefficient = rownames(coef_summary),
  Estimate = coef_summary[, 1],
  `CI Lower` = conf_intervals[4:10, 1],
  `CI Upper` = conf_intervals[4:10, 2]
)

new_data <- expand.grid(
  person_id = 1, 
  subclass = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1),
  med = c(0,1) 
) %>% 
mutate(
    person_id = ifelse(med ==0,1,2)
) %>% 
mutate(
    med= as.factor(med))

new_data$spline_term_0 <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_3 <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_6 <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))

new_data$med = as.factor(new_data$med)
new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

new_data <- new_data %>%
  mutate(
    med_label = ifelse(med == "1", "sema", "Met")
  )

new_data_summary <- new_data %>%
  group_by(relative_time, med_label) %>%
  summarize(mean_fitted = mean(fitted_values, na.rm = TRUE), .groups = 'drop')

p <- ggplot(new_data_summary, aes(x = relative_time, y = mean_fitted, color = med_label)) +
  geom_line(size = 1.2) +
  labs(
    title = "Smoothed Fitted Trends for Body Weight Over Time",
    x = "Relative Time (Months since Treatment Start)",
    y = "Fitted Body Weight",
    color = "Med"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  ) +
  scale_color_manual(values = c("sema" = "blue", "Met" = "green"))

# Print the exploratory picture
#p <- ggplot(data, aes(visit_start_date, avg_weight, col = factor(person_id))) + geom_line() + labs(x = "visit_start_date", y = "avg_weight", col = "person_id") + theme(legend.position = "none") + facet_wrap (~race_ethnicity+age_group)

print(p)

return(coef_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.5d5fae9e-32cf-46f9-a664-f7306546d4ff"),
    prop_score_sglt_met_data=Input(rid="ri.foundry.main.dataset.48e625e1-26ac-4a86-9330-5095859ad6e2")
)
sglt_effect_model <- function(prop_score_sglt_met_data) {
      library(dplyr)
    library(ggplot2)
    library(lme4)
    library(splines2)

# filter out sglt and met gropus
data <- prop_score_sglt_met_data %>% filter(is.na(avg_weight)== F)

summary <- data %>% 
mutate(med = ifelse(med == 0,"met","Sglt"),
avg_weight = as.numeric(avg_weight)) %>% 
group_by(med) %>% 
summarize(
    mean_weight = mean(avg_weight),
    median_weight = median(avg_weight),
    min_weight = min(avg_weight),
    max_weight = max(avg_weight)
)
print(summary)

# Create relative time variable for both sglt and met groups
data$relative_time <- with(data, ifelse(med == 1 & !is.na(earliest_SGLT_2_date),
                                        as.numeric((date - earliest_SGLT_2_date) / 30),
                                 ifelse(med == 0 & !is.na(earliest_metformin_date),
                                        as.numeric((date - earliest_metformin_date) / 30), 
                                        NA))) 
                                        

# Select longitudinal data 12 months before the treatment started
data <- data %>% filter(relative_time <=12 & relative_time >=-12) # goes back to max 12 months ago

# Ensure  relative_time are correctly formatted
data$relative_time <- as.numeric(data$relative_time)
data$med <- as.factor(data$med)

# Create spline terms to test for changes in effect over time
# Capture changes at 3 and 6 months (3*30 and 6*30 days)
data$spline_term_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))

# Mixed-effects model to assess changes in body weight after medicine started
model <- lmer(avg_weight ~ 
                med * relative_time  +  # Interaction between med and relative time
                spline_term_0 + 
                spline_term_3 +  # Spline term for change at 3 months
                spline_term_6 +  # Spline term for change at 6 months
                (1 | person_id/subclass),  # Random effects for person_id and subclass
              data = data)

# Print the model summary
print(summary(model))

# Extract coefficients and 95% CI
coef_summary <- summary(model)$coefficients

print(coef_summary)
print(rownames(coef_summary))
print(coef_summary[, 1])
# Calculate the 95% confidence intervals using confint()
conf_intervals <- confint(model, level = 0.95,method = "Wald")
print(conf_intervals[,1])
print(conf_intervals[,2])

# Combine coefficient estimates with their CI
coef_df <- data.frame(
  Coefficient = rownames(coef_summary),
  Estimate = coef_summary[, 1],
  `CI Lower` = conf_intervals[4:10, 1],
  `CI Upper` = conf_intervals[4:10, 2]
)

# Print fitted models
# Step 1: Create a new dataset for predictions
# Generate a sequence of relative times for plotting
new_data <- expand.grid(
  person_id = 1,  # Example: using one ID for illustration
  subclass = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1), # From -12 months to +12 months
  med = c(0,1)             # Both meds
) %>% 
mutate(
    person_id = ifelse(med ==0, person_id, 2)
) %>% 
mutate(
    med= as.factor(med)
)

# Capture changes at 3 and 6 months (3*30 and 6*30 days)
new_data$spline_term_0 <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_3 <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_6 <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))

# Step 2: Predict the fitted values from the model
new_data$med = as.factor(new_data$med)
new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

# Step 3: Add categorical labels for clarity
new_data <- new_data %>%
  mutate(
    med_label = ifelse(med == "1", "Sglt", "Met")
  )

# Step 4: Plot the results
p <- ggplot(new_data, aes(x = relative_time, y = fitted_values, color = med_label)) +
  geom_line(size = 1) +
  labs(
    title = "Fitted Trends for Body Weight Over Time",
    x = "Relative Time (Months since Treatment Start)",
    y = "Fitted Body Weight",
    color = "Med"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  ) +
  scale_color_manual(values = c("Sglt" = "blue", "Met" = "green"))

# Print the exploratory picture
#p <- ggplot(data, aes(visit_start_date, avg_weight, col = factor(person_id))) + geom_line() + labs(x = "visit_start_date", y = "avg_weight", col = "person_id") + theme(legend.position = "none") + facet_wrap (~race_ethnicity+age_group)

print(p)

return(coef_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.10d64a3d-82e2-4769-8c66-c0c1a5ac9c45"),
    prop_score_sglt_met_controlled_covid_data=Input(rid="ri.foundry.main.dataset.1be6d419-daff-43ba-9d05-8119233c52cc")
)
sglt_effect_model_controlled_covid <- function(prop_score_sglt_met_controlled_covid_data) {
  library(dplyr)
  library(ggplot2)
  library(lme4)
  library(splines2)

  data <- prop_score_sglt_met_controlled_covid_data %>% 
    filter(!is.na(avg_weight)) %>% 
    mutate(
      COVID_status = ifelse(
        med == 0 & COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date, "after_covid",
        ifelse(med == 1 & COVID_first_poslab_or_diagnosis_date <= earliest_SGLT_2_date, "after_covid", "before_covid")
      ),
      COVID_status = factor(COVID_status, levels = c("before_covid", "after_covid"))
    )

  summary <- data %>% 
    mutate(med = ifelse(med == 0, "met", "sema"), avg_weight = as.numeric(avg_weight)) %>%
    group_by(med) %>%
    summarize(
      mean_weight = mean(avg_weight),
      median_weight = median(avg_weight),
      min_weight = min(avg_weight),
      max_weight = max(avg_weight)
    )
  print(summary)

  data$relative_time <- with(data, ifelse(
    med == 1 & !is.na(earliest_SGLT_2_date),
    as.numeric((date - earliest_SGLT_2_date) / 30),
    ifelse(med == 0 & !is.na(earliest_metformin_date),
           as.numeric((date - earliest_metformin_date) / 30), 
           NA)
  ))

  data <- data %>% filter(relative_time <= 12 & relative_time >= -12)
  data$relative_time <- as.numeric(data$relative_time)
  data$med <- as.factor(data$med)

  spline_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = range(data$relative_time))
  spline_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = range(data$relative_time))
  spline_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = range(data$relative_time))

  colnames(spline_0) <- paste0("spline_term_0_", seq_len(ncol(spline_0)))
  colnames(spline_3) <- paste0("spline_term_3_", seq_len(ncol(spline_3)))
  colnames(spline_6) <- paste0("spline_term_6_", seq_len(ncol(spline_6)))

  data <- cbind(data, spline_0, spline_3, spline_6)

  model <- lmer(avg_weight ~ COVID_status + med * relative_time + 
                  spline_term_0_1 + spline_term_0_2 +
                  spline_term_3_1 + spline_term_3_2 +
                  spline_term_6_1 + spline_term_6_2 +
                  (1 | person_id/subclass), 
                data = data)
  print(summary(model))

  coef_summary <- summary(model)$coefficients
  conf_intervals <- confint(model, level = 0.95, method = "Wald")
  matching_rows <- intersect(rownames(conf_intervals), rownames(coef_summary))
  coef_df <- data.frame(
    Coefficient = matching_rows,
    Estimate = coef_summary[matching_rows, 1],
    `CI Lower` = conf_intervals[matching_rows, 1],
    `CI Upper` = conf_intervals[matching_rows, 2]
  )

  new_data <- expand.grid(
    person_id = 1,
    subclass = unique(data$subclass)[1],
    relative_time = seq(-12, 12, by = 1),
    med = c(0, 1),
    COVID_status = c("before_covid", "after_covid")
  ) %>%
    mutate(
      person_id = ifelse(med == 0 & COVID_status == "before_covid", person_id,
                         ifelse(med == 0 & COVID_status == "after_covid", 2,
                                ifelse(med == 1 & COVID_status == "before_covid", 3, 4))),
      med = as.factor(med),
      COVID_status = factor(COVID_status, levels = c("before_covid", "after_covid"))
    )

  spline_0_new <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = range(new_data$relative_time))
  spline_3_new <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = range(new_data$relative_time))
  spline_6_new <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = range(new_data$relative_time))

  colnames(spline_0_new) <- paste0("spline_term_0_", seq_len(ncol(spline_0_new)))
  colnames(spline_3_new) <- paste0("spline_term_3_", seq_len(ncol(spline_3_new)))
  colnames(spline_6_new) <- paste0("spline_term_6_", seq_len(ncol(spline_6_new)))

  new_data <- cbind(new_data, spline_0_new, spline_3_new, spline_6_new)

  fixed_formula <- as.formula(
    paste("~ COVID_status + med * relative_time +",
          paste(grep("^spline_term_", names(new_data), value = TRUE), collapse = " + "))
  )

  X <- model.matrix(fixed_formula, data = new_data)
  betas <- fixef(model)
  vcov_matrix <- as.matrix(vcov(model))

  missing_cols <- setdiff(names(betas), colnames(X))
  if (length(missing_cols) > 0) {
    X <- cbind(X, matrix(0, nrow = nrow(X), ncol = length(missing_cols),
                         dimnames = list(NULL, missing_cols)))
  }
  X <- X[, names(betas), drop = FALSE]

  new_data$fitted_values <- as.numeric(X %*% betas)
  XV <- X %*% vcov_matrix
  pred_se <- sqrt(rowSums(XV * X))
  new_data$conf_low <- new_data$fitted_values - 1.96 * pred_se
  new_data$conf_high <- new_data$fitted_values + 1.96 * pred_se

  new_data <- new_data %>%
    mutate(med_label = ifelse(med == "1", "sema", "Met"))
  
  new_data_summary <- new_data %>%
  group_by(relative_time, med_label) %>%
  summarize(mean_fitted = mean(fitted_values, na.rm = TRUE),mean_conf_low = mean(conf_low, na.rm=T),mean_conf_high = mean(conf_high, na.rm=T), .groups = 'drop')

  p <- ggplot(new_data_summary, aes(x = relative_time, y = mean_fitted, color = med_label, fill = med_label)) +
    geom_line(size = 1.2) +
    geom_ribbon(aes(ymin = mean_conf_low, ymax = mean_conf_high), alpha = 0.2, color = NA) +
    labs(
      title = "Predicted Body Weight with 95% CI",
      x = "Relative Time (Months since Treatment Start)",
      y = "Fitted Body Weight",
      color = "Medication",
      fill = "Medication"
    ) +
    theme_minimal() +
    theme(
      legend.position = "top",
      legend.title = element_text(size = 10),
      legend.text = element_text(size = 9)
    ) +
    scale_color_manual(values = c("sema" = "blue", "Met" = "green")) +
    scale_fill_manual(values = c("sema" = "blue", "Met" = "green"))

  print(p)
  print(coef_df)
  return(new_data_summary)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.d9ca886d-264b-4d29-ab4b-06137875dab4"),
    prop_score_sglt_met_female_hivN_data=Input(rid="ri.foundry.main.dataset.da794c51-f5b1-4da2-9022-8914b8840909")
)
sglt_effect_model_female_hivN <- function(prop_score_sglt_met_female_hivN_data) {
    library(dplyr)
    library(ggplot2)
    library(lme4)
    library(splines2)

# filter out sglt and met gropus
data <- prop_score_sglt_met_female_hivN_data %>% filter(is.na(avg_weight)== F) %>% 
mutate(
    COVID_status = ifelse(
        med ==0 & COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date, "after_covid",
        ifelse(med ==1 & COVID_first_poslab_or_diagnosis_date <= earliest_SGLT_2_date, "after_covid","before_covid")
    )
) %>% 
mutate(
    COVID_status = factor(COVID_status, levels = c("before_covid","after_covid"))
)

summary <- data %>% 
mutate(med = ifelse(med == 0,"met","sglt"),
avg_weight = as.numeric(avg_weight)) %>% 
group_by(med) %>% 
summarize(
    mean_weight = mean(avg_weight),
    median_weight = median(avg_weight),
    min_weight = min(avg_weight),
    max_weight = max(avg_weight)
)
print(summary)

# Create relative time variable for both sglt and met groups
data$relative_time <- with(data, ifelse(med == 1 & !is.na(earliest_SGLT_2_date),
                                        as.numeric((date - earliest_SGLT_2_date) / 30),
                                 ifelse(med == 0 & !is.na(earliest_metformin_date),
                                        as.numeric((date - earliest_metformin_date) / 30), 
                                        NA))) 
                                        

# Select longitudinal data 12 months before the treatment started
data <- data %>% filter(relative_time <=12 & relative_time >=-12) # goes back to max 12 months ago

# Ensure  relative_time are correctly formatted
data$relative_time <- as.numeric(data$relative_time)
data$med <- as.factor(data$med)

# Create spline terms to test for changes in effect over time
# Capture changes at 3 and 6 months (3*30 and 6*30 days)
data$spline_term_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))

# Mixed-effects model to assess changes in body weight after medicine started
model <- lmer(avg_weight ~ 
                COVID_status + 
                med * relative_time  +  # Interaction between med and relative time
                spline_term_0 + 
                spline_term_3 +  # Spline term for change at 3 months
                spline_term_6 +  # Spline term for change at 6 months
                (1 | person_id/subclass),  # Random effects for person_id and subclass
              data = data)

# Print the model summary
print(summary(model))

# Extract coefficients and 95% CI
coef_summary <- summary(model)$coefficients

print(coef_summary)
print(rownames(coef_summary))
print(coef_summary[, 1])
# Calculate the 95% confidence intervals using confint()
conf_intervals <- confint(model, level = 0.95,method = "Wald")
print(conf_intervals[,1])
print(conf_intervals[,2])

# Combine coefficient estimates with their CI
coef_df <- data.frame(
  Coefficient = rownames(coef_summary),
  Estimate = coef_summary[, 1],
  `CI Lower` = conf_intervals[4:11, 1],
  `CI Upper` = conf_intervals[4:11, 2]
)

# Print fitted models
# Step 1: Create a new dataset for predictions
# Generate a sequence of relative times for plotting
new_data <- expand.grid(
  person_id = 1,  # Example: using one ID for illustration
  subclass = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1), # From -12 months to +12 months
  med = c(0,1),             # Both meds
  COVID_status = c("before_covid","after_covid")
) %>% 
mutate(
    person_id = ifelse(med ==0, person_id, 2)
) %>% 
mutate(
    med= as.factor(med),
    COVID_status = as.factor(COVID_status)
)

# Capture changes at 3 and 6 months (3*30 and 6*30 days)
new_data$spline_term_0 <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_3 <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_6 <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))

# Step 2: Predict the fitted values from the model
new_data$med = as.factor(new_data$med)
new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

# Step 3: Add categorical labels for clarity
new_data <- new_data %>%
  mutate(
    med_label = ifelse(med == "1", "Sglt", "Met")
  )

# Step 4: Plot the results
p <- ggplot(new_data, aes(x = relative_time, y = fitted_values, color = med_label)) +
  geom_line(size = 1) +
  labs(
    title = "Fitted Trends for Body Weight Over Time (female * HIV-)",
    x = "Relative Time (Months since Treatment Start)",
    y = "Fitted Body Weight",
    color = "Med"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  ) +
  scale_color_manual(values = c("Sglt" = "blue", "Met" = "green"))

# Print the exploratory picture
#p <- ggplot(data, aes(visit_start_date, avg_weight, col = factor(person_id))) + geom_line() + labs(x = "visit_start_date", y = "avg_weight", col = "person_id") + theme(legend.position = "none") + facet_wrap (~race_ethnicity+age_group)

print(p)

return(coef_df)
    
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.8c653386-7501-4a7a-bcf6-3de4e26ef452"),
    prop_score_sglt_met_female_hivP_data=Input(rid="ri.foundry.main.dataset.53d7bbfe-06b6-4177-aac4-de984c49cbfa")
)
sglt_effect_model_female_hivP <- function(prop_score_sglt_met_female_hivP_data) {
    library(dplyr)
    library(ggplot2)
    library(lme4)
    library(splines2)

# filter out sglt and met gropus
data <- prop_score_sglt_met_female_hivP_data %>% filter(is.na(avg_weight)== F) %>% 
mutate(
    COVID_status = ifelse(
        med ==0 & COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date, "after_covid",
        ifelse(med ==1 & COVID_first_poslab_or_diagnosis_date <= earliest_SGLT_2_date, "after_covid","before_covid")
    )
) %>% 
mutate(
    COVID_status = factor(COVID_status, levels = c("before_covid","after_covid"))
)

summary <- data %>% 
mutate(med = ifelse(med == 0,"met","sglt"),
avg_weight = as.numeric(avg_weight)) %>% 
group_by(med) %>% 
summarize(
    mean_weight = mean(avg_weight),
    median_weight = median(avg_weight),
    min_weight = min(avg_weight),
    max_weight = max(avg_weight)
)
print(summary)

# Create relative time variable for both sglt and met groups
data$relative_time <- with(data, ifelse(med == 1 & !is.na(earliest_SGLT_2_date),
                                        as.numeric((date - earliest_SGLT_2_date) / 30),
                                 ifelse(med == 0 & !is.na(earliest_metformin_date),
                                        as.numeric((date - earliest_metformin_date) / 30), 
                                        NA))) 
                                        

# Select longitudinal data 12 months before the treatment started
data <- data %>% filter(relative_time <=12 & relative_time >=-12) # goes back to max 12 months ago

# Ensure  relative_time are correctly formatted
data$relative_time <- as.numeric(data$relative_time)
data$med <- as.factor(data$med)

# Create spline terms to test for changes in effect over time
# Capture changes at 3 and 6 months (3*30 and 6*30 days)
data$spline_term_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))

# Mixed-effects model to assess changes in body weight after medicine started
model <- lmer(avg_weight ~ 
                COVID_status + 
                med * relative_time  +  # Interaction between med and relative time
                spline_term_0 + 
                spline_term_3 +  # Spline term for change at 3 months
                spline_term_6 +  # Spline term for change at 6 months
                (1 | person_id/subclass),  # Random effects for person_id and subclass
              data = data)

# Print the model summary
print(summary(model))

# Extract coefficients and 95% CI
coef_summary <- summary(model)$coefficients

print(coef_summary)
print(rownames(coef_summary))
print(coef_summary[, 1])
# Calculate the 95% confidence intervals using confint()
conf_intervals <- confint(model, level = 0.95,method = "Wald")
print(conf_intervals[,1])
print(conf_intervals[,2])

# Combine coefficient estimates with their CI
coef_df <- data.frame(
  Coefficient = rownames(coef_summary),
  Estimate = coef_summary[, 1],
  `CI Lower` = conf_intervals[4:11, 1],
  `CI Upper` = conf_intervals[4:11, 2]
)

# Print fitted models
# Step 1: Create a new dataset for predictions
# Generate a sequence of relative times for plotting
new_data <- expand.grid(
  person_id = 1,  # Example: using one ID for illustration
  subclass = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1), # From -12 months to +12 months
  med = c(0,1),             # Both meds
  COVID_status = c("before_covid","after_covid")
) %>% 
mutate(
    person_id = ifelse(med ==0, person_id, 2)
) %>% 
mutate(
    med= as.factor(med),
    COVID_status = as.factor(COVID_status)
)

# Capture changes at 3 and 6 months (3*30 and 6*30 days)
new_data$spline_term_0 <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_3 <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_6 <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))

# Step 2: Predict the fitted values from the model
new_data$med = as.factor(new_data$med)
new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

# Step 3: Add categorical labels for clarity
new_data <- new_data %>%
  mutate(
    med_label = ifelse(med == "1", "Sglt", "Met")
  )

# Step 4: Plot the results
p <- ggplot(new_data, aes(x = relative_time, y = fitted_values, color = med_label)) +
  geom_line(size = 1) +
  labs(
    title = "Fitted Trends for Body Weight Over Time (female * HIV+)",
    x = "Relative Time (Months since Treatment Start)",
    y = "Fitted Body Weight",
    color = "Med"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  ) +
  scale_color_manual(values = c("Sglt" = "blue", "Met" = "green"))

# Print the exploratory picture
#p <- ggplot(data, aes(visit_start_date, avg_weight, col = factor(person_id))) + geom_line() + labs(x = "visit_start_date", y = "avg_weight", col = "person_id") + theme(legend.position = "none") + facet_wrap (~race_ethnicity+age_group)

print(p)

return(coef_df)
    
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.54994375-5422-4468-9e34-30bd10b1a5c6"),
    prop_score_sglt_met_male_hivN_data=Input(rid="ri.foundry.main.dataset.152ae389-c52c-4e6c-a194-0693fc845220")
)
sglt_effect_model_male_hivN <- function(prop_score_sglt_met_male_hivN_data) {
    library(dplyr)
    library(ggplot2)
    library(lme4)
    library(splines2)

# filter out sglt and met gropus
data <- prop_score_sglt_met_male_hivN_data %>% filter(is.na(avg_weight)== F) %>% 
mutate(
    COVID_status = ifelse(
        med ==0 & COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date, "after_covid",
        ifelse(med ==1 & COVID_first_poslab_or_diagnosis_date <= earliest_SGLT_2_date, "after_covid","before_covid")
    )
) %>% 
mutate(
    COVID_status = factor(COVID_status, levels = c("before_covid","after_covid"))
)

summary <- data %>% 
mutate(med = ifelse(med == 0,"met","sglt"),
avg_weight = as.numeric(avg_weight)) %>% 
group_by(med) %>% 
summarize(
    mean_weight = mean(avg_weight),
    median_weight = median(avg_weight),
    min_weight = min(avg_weight),
    max_weight = max(avg_weight)
)
print(summary)

# Create relative time variable for both sglt and met groups
data$relative_time <- with(data, ifelse(med == 1 & !is.na(earliest_SGLT_2_date),
                                        as.numeric((date - earliest_SGLT_2_date) / 30),
                                 ifelse(med == 0 & !is.na(earliest_metformin_date),
                                        as.numeric((date - earliest_metformin_date) / 30), 
                                        NA))) 
                                        

# Select longitudinal data 12 months before the treatment started
data <- data %>% filter(relative_time <=12 & relative_time >=-12) # goes back to max 12 months ago

# Ensure  relative_time are correctly formatted
data$relative_time <- as.numeric(data$relative_time)
data$med <- as.factor(data$med)

# Create spline terms to test for changes in effect over time
# Capture changes at 3 and 6 months (3*30 and 6*30 days)
data$spline_term_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))

# Mixed-effects model to assess changes in body weight after medicine started
model <- lmer(avg_weight ~ 
                COVID_status + 
                med * relative_time  +  # Interaction between med and relative time
                spline_term_0 + 
                spline_term_3 +  # Spline term for change at 3 months
                spline_term_6 +  # Spline term for change at 6 months
                (1 | person_id/subclass),  # Random effects for person_id and subclass
              data = data)

# Print the model summary
print(summary(model))

# Extract coefficients and 95% CI
coef_summary <- summary(model)$coefficients

print(coef_summary)
print(rownames(coef_summary))
print(coef_summary[, 1])
# Calculate the 95% confidence intervals using confint()
conf_intervals <- confint(model, level = 0.95,method = "Wald")
print(conf_intervals[,1])
print(conf_intervals[,2])

# Combine coefficient estimates with their CI
coef_df <- data.frame(
  Coefficient = rownames(coef_summary),
  Estimate = coef_summary[, 1],
  `CI Lower` = conf_intervals[4:11, 1],
  `CI Upper` = conf_intervals[4:11, 2]
)

# Print fitted models
# Step 1: Create a new dataset for predictions
# Generate a sequence of relative times for plotting
new_data <- expand.grid(
  person_id = 1,  # Example: using one ID for illustration
  subclass = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1), # From -12 months to +12 months
  med = c(0,1),             # Both meds
  COVID_status = c("before_covid","after_covid")
) %>% 
mutate(
    person_id = ifelse(med ==0, person_id, 2)
) %>% 
mutate(
    med= as.factor(med),
    COVID_status = as.factor(COVID_status)
)

# Capture changes at 3 and 6 months (3*30 and 6*30 days)
new_data$spline_term_0 <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_3 <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_6 <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))

# Step 2: Predict the fitted values from the model
new_data$med = as.factor(new_data$med)
new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

# Step 3: Add categorical labels for clarity
new_data <- new_data %>%
  mutate(
    med_label = ifelse(med == "1", "Sglt", "Met")
  )

# Step 4: Plot the results
p <- ggplot(new_data, aes(x = relative_time, y = fitted_values, color = med_label)) +
  geom_line(size = 1) +
  labs(
    title = "Fitted Trends for Body Weight Over Time (male * HIV-)",
    x = "Relative Time (Months since Treatment Start)",
    y = "Fitted Body Weight",
    color = "Med"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  ) +
  scale_color_manual(values = c("Sglt" = "blue", "Met" = "green"))

# Print the exploratory picture
#p <- ggplot(data, aes(visit_start_date, avg_weight, col = factor(person_id))) + geom_line() + labs(x = "visit_start_date", y = "avg_weight", col = "person_id") + theme(legend.position = "none") + facet_wrap (~race_ethnicity+age_group)

print(p)

return(coef_df)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.76c5956c-4d03-4e2b-aaef-beac553386ae"),
    prop_score_sglt_met_male_hivP_data=Input(rid="ri.foundry.main.dataset.6c3d5967-e226-4050-8c5d-fc6401b63018")
)
sglt_effect_model_male_hivP <- function(prop_score_sglt_met_male_hivP_data) {
    library(dplyr)
    library(ggplot2)
    library(lme4)
    library(splines2)

# filter out sglt and met gropus
data <- prop_score_sglt_met_male_hivP_data %>% filter(is.na(avg_weight)== F) %>% 
mutate(
    COVID_status = ifelse(
        med ==0 & COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date, "after_covid",
        ifelse(med ==1 & COVID_first_poslab_or_diagnosis_date <= earliest_SGLT_2_date, "after_covid","before_covid")
    )
) %>% 
mutate(
    COVID_status = factor(COVID_status, levels = c("before_covid","after_covid"))
)

summary <- data %>% 
mutate(med = ifelse(med == 0,"met","sglt"),
avg_weight = as.numeric(avg_weight)) %>% 
group_by(med) %>% 
summarize(
    mean_weight = mean(avg_weight),
    median_weight = median(avg_weight),
    min_weight = min(avg_weight),
    max_weight = max(avg_weight)
)
print(summary)

# Create relative time variable for both sglt and met groups
data$relative_time <- with(data, ifelse(med == 1 & !is.na(earliest_SGLT_2_date),
                                        as.numeric((date - earliest_SGLT_2_date) / 30),
                                 ifelse(med == 0 & !is.na(earliest_metformin_date),
                                        as.numeric((date - earliest_metformin_date) / 30), 
                                        NA))) 
                                        

# Select longitudinal data 12 months before the treatment started
data <- data %>% filter(relative_time <=12 & relative_time >=-12) # goes back to max 12 months ago

# Ensure  relative_time are correctly formatted
data$relative_time <- as.numeric(data$relative_time)
data$med <- as.factor(data$med)

# Create spline terms to test for changes in effect over time
# Capture changes at 3 and 6 months (3*30 and 6*30 days)
data$spline_term_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))

# Mixed-effects model to assess changes in body weight after medicine started
model <- lmer(avg_weight ~ 
                COVID_status + 
                med * relative_time  +  # Interaction between med and relative time
                spline_term_0 + 
                spline_term_3 +  # Spline term for change at 3 months
                spline_term_6 +  # Spline term for change at 6 months
                (1 | person_id/subclass),  # Random effects for person_id and subclass
              data = data)

# Print the model summary
print(summary(model))

# Extract coefficients and 95% CI
coef_summary <- summary(model)$coefficients

print(coef_summary)
print(rownames(coef_summary))
print(coef_summary[, 1])
# Calculate the 95% confidence intervals using confint()
conf_intervals <- confint(model, level = 0.95,method = "Wald")
print(conf_intervals[,1])
print(conf_intervals[,2])

# Combine coefficient estimates with their CI
coef_df <- data.frame(
  Coefficient = rownames(coef_summary),
  Estimate = coef_summary[, 1],
  `CI Lower` = conf_intervals[4:11, 1],
  `CI Upper` = conf_intervals[4:11, 2]
)

# Print fitted models
# Step 1: Create a new dataset for predictions
# Generate a sequence of relative times for plotting
new_data <- expand.grid(
  person_id = 1,  # Example: using one ID for illustration
  subclass = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1), # From -12 months to +12 months
  med = c(0,1),             # Both meds
  COVID_status = c("before_covid","after_covid")
) %>% 
mutate(
    person_id = ifelse(med ==0, person_id, 2)
) %>% 
mutate(
    med= as.factor(med),
    COVID_status = as.factor(COVID_status)
)

# Capture changes at 3 and 6 months (3*30 and 6*30 days)
new_data$spline_term_0 <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_3 <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_6 <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))

# Step 2: Predict the fitted values from the model
new_data$med = as.factor(new_data$med)
new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

# Step 3: Add categorical labels for clarity
new_data <- new_data %>%
  mutate(
    med_label = ifelse(med == "1", "Sglt", "Met")
  )

# Step 4: Plot the results
p <- ggplot(new_data, aes(x = relative_time, y = fitted_values, color = med_label)) +
  geom_line(size = 1) +
  labs(
    title = "Fitted Trends for Body Weight Over Time (male * HIV+)",
    x = "Relative Time (Months since Treatment Start)",
    y = "Fitted Body Weight",
    color = "Med"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  ) +
  scale_color_manual(values = c("Sglt" = "blue", "Met" = "green"))

# Print the exploratory picture
#p <- ggplot(data, aes(visit_start_date, avg_weight, col = factor(person_id))) + geom_line() + labs(x = "visit_start_date", y = "avg_weight", col = "person_id") + theme(legend.position = "none") + facet_wrap (~race_ethnicity+age_group)

print(p)

return(coef_df)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.a2f5059c-4762-47dc-b7e3-fe83e0774606"),
    prop_score_sglt_met_controlled_covid_data=Input(rid="ri.foundry.main.dataset.1be6d419-daff-43ba-9d05-8119233c52cc")
)
sglt_effect_model_stratified_after_covid <- function(prop_score_sglt_met_controlled_covid_data) {
      library(dplyr)
    library(ggplot2)
    library(lme4)
    library(splines2)

data <- prop_score_sglt_met_controlled_covid_data %>% filter(is.na(avg_weight)== F) %>% 
mutate(
    COVID_status = ifelse(
        med ==0 & COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date, "after_covid",
        ifelse(med ==1 & COVID_first_poslab_or_diagnosis_date <= earliest_SGLT_2_date, "after_covid","before_covid")
    )
) %>% 
filter(
    COVID_status == "after_covid"
)

summary <- data %>% 
mutate(med = ifelse(med == 0,"met","sglt"),
avg_weight = as.numeric(avg_weight)) %>% 
group_by(med) %>% 
summarize(
    mean_weight = mean(avg_weight),
    median_weight = median(avg_weight),
    min_weight = min(avg_weight),
    max_weight = max(avg_weight)
)
print(summary)

data$relative_time <- with(data, ifelse(med == 1 & !is.na(earliest_SGLT_2_date),
                                        as.numeric((date - earliest_SGLT_2_date) / 30),
                                 ifelse(med == 0 & !is.na(earliest_metformin_date),
                                        as.numeric((date - earliest_metformin_date) / 30), 
                                        NA))) 
                                        

data <- data %>% filter(relative_time <=12 & relative_time >=-12) # goes back to max 12 months ago

data$relative_time <- as.numeric(data$relative_time)
data$med <- as.factor(data$med)

data$spline_term_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))

model <- lmer(avg_weight ~ 
                med * relative_time  +  
                spline_term_0 + 
                spline_term_3 + 
                spline_term_6 + 
                (1 | person_id/subclass),  
              data = data)

print(summary(model))

coef_summary <- summary(model)$coefficients

print(coef_summary)
print(rownames(coef_summary))
print(coef_summary[, 1])
conf_intervals <- confint(model, level = 0.95,method = "Wald")
print(conf_intervals[,1])
print(conf_intervals[,2])

coef_df <- data.frame(
  Coefficient = rownames(coef_summary),
  Estimate = coef_summary[, 1],
  `CI Lower` = conf_intervals[4:10, 1],
  `CI Upper` = conf_intervals[4:10, 2]
)

new_data <- expand.grid(
  person_id = 1,  
  subclass = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1), 
  med = c(0,1)     
) %>% 
mutate(
    person_id = ifelse(med ==0,1,2)
) %>% 
mutate(
    med= as.factor(med))

new_data$spline_term_0 <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_3 <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_6 <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))

new_data$med = as.factor(new_data$med)
new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

new_data <- new_data %>%
  mutate(
    med_label = ifelse(med == "1", "sglt", "Met")
  )

new_data_summary <- new_data %>%
  group_by(relative_time, med_label) %>%
  summarize(mean_fitted = mean(fitted_values, na.rm = TRUE), .groups = 'drop')

p <- ggplot(new_data_summary, aes(x = relative_time, y = mean_fitted, color = med_label)) +
  geom_line(size = 1.2) +
  labs(
    title = "Smoothed Fitted Trends for Body Weight Over Time",
    x = "Relative Time (Months since Treatment Start)",
    y = "Fitted Body Weight",
    color = "Med"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  ) +
  scale_color_manual(values = c("sglt" = "blue", "Met" = "green"))

print(p)

return(coef_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.bc99d382-ea33-4e65-9e80-a70faeb0b244"),
    prop_score_sglt_met_controlled_covid_data=Input(rid="ri.foundry.main.dataset.1be6d419-daff-43ba-9d05-8119233c52cc")
)
sglt_effect_model_stratified_before_covid <- function(prop_score_sglt_met_controlled_covid_data) {
      library(dplyr)
    library(ggplot2)
    library(lme4)
    library(splines2)

data <- prop_score_sglt_met_controlled_covid_data %>% filter(is.na(avg_weight)== F) %>% 
mutate(
    COVID_status = ifelse(
        med ==0 & COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date, "after_covid",
        ifelse(med ==1 & COVID_first_poslab_or_diagnosis_date <= earliest_SGLT_2_date, "after_covid","before_covid")
    )
) %>% 
filter(
    COVID_status == "before_covid"
)

summary <- data %>% 
mutate(med = ifelse(med == 0,"met","sglt"),
avg_weight = as.numeric(avg_weight)) %>% 
group_by(med) %>% 
summarize(
    mean_weight = mean(avg_weight),
    median_weight = median(avg_weight),
    min_weight = min(avg_weight),
    max_weight = max(avg_weight)
)
print(summary)

data$relative_time <- with(data, ifelse(med == 1 & !is.na(earliest_SGLT_2_date),
                                        as.numeric((date - earliest_SGLT_2_date) / 30),
                                 ifelse(med == 0 & !is.na(earliest_metformin_date),
                                        as.numeric((date - earliest_metformin_date) / 30), 
                                        NA))) 
                                        

data <- data %>% filter(relative_time <=12 & relative_time >=-12) # goes back to max 12 months ago

data$relative_time <- as.numeric(data$relative_time)
data$med <- as.factor(data$med)

data$spline_term_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))

model <- lmer(avg_weight ~ 
                med * relative_time  +  
                spline_term_0 + 
                spline_term_3 +  
                spline_term_6 +  
                (1 | person_id/subclass),  
              data = data)

print(summary(model))

coef_summary <- summary(model)$coefficients

print(coef_summary)
print(rownames(coef_summary))
print(coef_summary[, 1])
conf_intervals <- confint(model, level = 0.95,method = "Wald")
print(conf_intervals[,1])
print(conf_intervals[,2])

coef_df <- data.frame(
  Coefficient = rownames(coef_summary),
  Estimate = coef_summary[, 1],
  `CI Lower` = conf_intervals[4:10, 1],
  `CI Upper` = conf_intervals[4:10, 2]
)

new_data <- expand.grid(
  person_id = 1,n
  subclass = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1), 
  med = c(0,1) 
) %>% 
mutate(
    person_id = ifelse(med ==0,1,2)
) %>% 
mutate(
    med= as.factor(med))

new_data$spline_term_0 <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_3 <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_6 <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))

new_data$med = as.factor(new_data$med)
new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

new_data <- new_data %>%
  mutate(
    med_label = ifelse(med == "1", "sglt", "Met")
  )

new_data_summary <- new_data %>%
  group_by(relative_time, med_label) %>%
  summarize(mean_fitted = mean(fitted_values, na.rm = TRUE), .groups = 'drop')

p <- ggplot(new_data_summary, aes(x = relative_time, y = mean_fitted, color = med_label)) +
  geom_line(size = 1.2) +
  labs(
    title = "Smoothed Fitted Trends for Body Weight Over Time",
    x = "Relative Time (Months since Treatment Start)",
    y = "Fitted Body Weight",
    color = "Med"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  ) +
  scale_color_manual(values = c("sglt" = "blue", "Met" = "green"))

print(p)

return(coef_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.e54b3fd1-e6bf-4d79-8fca-882dced2bd5e"),
    Sglt_nr=Input(rid="ri.foundry.main.dataset.6894d2a2-73a4-4da6-8c4d-d388e8286cce"),
    sglt_joined_data=Input(rid="ri.foundry.main.dataset.8de093d9-0fd0-41d6-bd3a-07242c4a05a1")
)
sglt_responder_flag <- function(Sglt_nr, sglt_joined_data) {
  library(dplyr)
  library(tidyr)
  
  joined <- sglt_joined_data
  med_data <- Sglt_nr %>% mutate(start_date = earliest_SGLT_2_date)

  compute_response <- function(df, months) {
    target_day <- months * 30.44
    response_df <- df %>%
      filter(between(days_from_start, -365, 365)) %>%
      group_by(person_id) %>%
      summarise(
        before_weight = avg_weight[which.max(date[days_from_start <= 0])],
        after_weight = avg_weight[which.min(abs(days_from_start - target_day))],
        .groups = "drop"
      ) %>%
      mutate(
        !!paste0("month", months, "_responder") := (after_weight - before_weight)/before_weight * 100 <= -5
      ) %>%
      select(person_id, ends_with("_responder"))
    
    return(response_df)
  }

  responses <- list(
    compute_response(joined, 3),
    compute_response(joined, 6),
    compute_response(joined, 12)
  )

  full_flags <- Reduce(function(x, y) full_join(x, y, by = "person_id"), responses)

  return(med_data %>% left_join(full_flags, by = "person_id"))
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.3dbe2d3d-800f-4707-ab59-1eb7faa95a7d"),
    sglt_responder_predict_flag=Input(rid="ri.foundry.main.dataset.144f87c0-e8d1-47c1-b3d5-6a660a7f564f")
)
sglt_responder_model12 <- function(sglt_responder_predict_flag) {
  library(tidyr)
  library(dplyr)
  library(forcats)
  
  sglt_responder_predict_flag <- sglt_responder_predict_flag %>%
    mutate(month12_nonresponder = ifelse(month12_responder == TRUE, 0, 1)) %>% 
    filter(sex %in% c("FEMALE", "MALE"), race_ethnicity !="Unknown") %>% 
    mutate(
        race_ethnicity = fct_relevel(race_ethnicity, "White Non-Hispanic"),
        CCI_cat = case_when(
            MAX_CCI >=1 & MAX_CCI <=2 ~ '1-2', 
            MAX_CCI >=3 & MAX_CCI <=5 ~ '3-5', 
            MAX_CCI > 5 ~ '>5',
            TRUE ~ '0'
        )
    ) %>% 
    mutate(
        CCI_cat = fct_relevel(CCI_cat, "0")
    )
    
  
  model <- glm(
    month12_nonresponder ~ sex + current_age + race_ethnicity + CCI_cat + ANY_HIV,
    data = sglt_responder_predict_flag,
    family = binomial(link = "logit")
  )
  
  or <- exp(coef(model))
  ci <- exp(confint(model))
  print(or)
  print(ci)
  odds_ratio_df <- data.frame(
    term = names(or),
    OR = round(or, 3),
    CI_lower = round(ci[, 1], 3),
    CI_upper = round(ci[, 2], 3),
    row.names = NULL
  )
  
  return(odds_ratio_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.be6412b0-7a81-45be-8486-41e65b7d09fa"),
    sglt_responder_predict_flag=Input(rid="ri.foundry.main.dataset.144f87c0-e8d1-47c1-b3d5-6a660a7f564f")
)
sglt_responder_model3 <- function(sglt_responder_predict_flag) {
  library(tidyr)
  library(dplyr)
  library(forcats)
  
  sglt_responder_predict_flag <- sglt_responder_predict_flag %>%
    mutate(month3_nonresponder = ifelse(month3_responder == TRUE, 0, 1)) %>% 
    filter(sex %in% c("FEMALE", "MALE"), race_ethnicity !="Unknown") %>% 
    mutate(
        race_ethnicity = fct_relevel(race_ethnicity, "White Non-Hispanic"),
        CCI_cat = case_when(
            MAX_CCI >=1 & MAX_CCI <=2 ~ '1-2', 
            MAX_CCI >=3 & MAX_CCI <=5 ~ '3-5', 
            MAX_CCI > 5 ~ '>5',
            TRUE ~ '0'
        )
    ) %>% 
    mutate(
        CCI_cat = fct_relevel(CCI_cat, "0")
    )
  
  model <- glm(
    month3_nonresponder ~ sex + current_age + race_ethnicity + CCI_cat + ANY_HIV,
    data = sglt_responder_predict_flag,
    family = binomial(link = "logit")
  )
  
  or <- exp(coef(model))
  ci <- exp(confint(model))
  print(or)
  print(ci)
  odds_ratio_df <- data.frame(
    term = names(or),
    OR = round(or, 3),
    CI_lower = round(ci[, 1], 3),
    CI_upper = round(ci[, 2], 3),
    row.names = NULL
  )
  
  return(odds_ratio_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.70b34c2f-a815-4e8d-9b6b-eac49cbab05c"),
    sglt_responder_predict_flag=Input(rid="ri.foundry.main.dataset.144f87c0-e8d1-47c1-b3d5-6a660a7f564f")
)
sglt_responder_model6 <- function(sglt_responder_predict_flag) {
  library(tidyr)
  library(dplyr)
  library(forcats)

  sglt_responder_predict_flag <- sglt_responder_predict_flag %>%
    mutate(month6_nonresponder = ifelse(month6_responder == TRUE, 0, 1)) %>% 
    filter(sex %in% c("FEMALE", "MALE"), race_ethnicity !="Unknown") %>% 
    mutate(
        race_ethnicity = fct_relevel(race_ethnicity, "White Non-Hispanic"),
        CCI_cat = case_when(
            MAX_CCI >=1 & MAX_CCI <=2 ~ '1-2', 
            MAX_CCI >=3 & MAX_CCI <=5 ~ '3-5', 
            MAX_CCI > 5 ~ '>5',
            TRUE ~ '0'
        )
    ) %>% 
    mutate(
        CCI_cat = fct_relevel(CCI_cat, "0")
    )
    
  model <- glm(
    month6_nonresponder ~ sex + current_age + race_ethnicity + CCI_cat + ANY_HIV,
    data = sglt_responder_predict_flag,
    family = binomial(link = "logit")
  )
  
  or <- exp(coef(model))
  ci <- exp(confint(model))
  print(or)
  print(ci)
  odds_ratio_df <- data.frame(
    term = names(or),
    OR = round(or, 3),
    CI_lower = round(ci[, 1], 3),
    CI_upper = round(ci[, 2], 3),
    row.names = NULL
  )
  
  return(odds_ratio_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.144f87c0-e8d1-47c1-b3d5-6a660a7f564f"),
    Sglt_nr=Input(rid="ri.foundry.main.dataset.6894d2a2-73a4-4da6-8c4d-d388e8286cce"),
    sglt_joined_data=Input(rid="ri.foundry.main.dataset.8de093d9-0fd0-41d6-bd3a-07242c4a05a1")
)
sglt_responder_predict_flag <- function(Sglt_nr, sglt_joined_data) {
  library(dplyr)
  library(tidyr)

  joined <- sglt_joined_data
  med_data <- Sglt_nr %>% mutate(start_date = earliest_SGLT_2_date)

  compute_response_window <- function(df, months) {
    max_day <- months * 30.44
    df %>%
      filter(days_from_start >= 0, days_from_start <= max_day) %>%
      group_by(person_id) %>%
      summarise(
        min_weight = min(avg_weight[days_from_start <= max_day], na.rm = TRUE),
        last_weight = avg_weight[which.min(abs(days_from_start - 0))],
        .groups = "drop"
      ) %>%
      mutate(
        !!paste0("month", months, "_responder") :=
          (last_weight - min_weight) / last_weight >= 0.05
      ) %>%
      select(person_id, ends_with("_responder"))
  }

  responses <- list(
    compute_response_window(joined, 3),
    compute_response_window(joined, 6),
    compute_response_window(joined, 12)
  )

  full_flags <- Reduce(function(x, y) full_join(x, y, by = "person_id"), responses)

  result <- med_data %>% left_join(full_flags, by = "person_id")
  return(result)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.b41795db-7472-4b88-9932-3a8448827944"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
summary_statistics <- function(Wide_main_dataset) {

med_columns <- c("earliest_tirzepatide_date", 
                 "earliest_semaglutide_date", 
                 "earliest_metformin_date", 
                 "earliest_SGLT_2_date")

# Total number of patients
total_people <- nrow(Wide_main_dataset)

# Count the number of people with a non-null date for each medication
med_counts_per_drug <- sapply(med_columns, function(col) sum(!is.na(Wide_main_dataset[[col]])))

# Count how many people have more than 1 non-null date (meaning they took more than 1 medication)
# This works because each date column is only populated if the patient took the drug.
med_counts <- rowSums(!is.na(Wide_main_dataset[, med_columns, drop = FALSE]))

more_than_one_med <- sum(med_counts > 1)

# Create a summary table
summary_df <- data.frame(
    Category = c("Total People", 
                 "Tirzepatide", 
                 "Semaglutide", 
                 "Metformin", 
                 "SGLT2", 
                 "People with >1 Medication"),
    Count = c(total_people, 
              med_counts_per_drug["earliest_tirzepatide_date"],
              med_counts_per_drug["earliest_semaglutide_date"],
              med_counts_per_drug["earliest_metformin_date"],
              med_counts_per_drug["earliest_SGLT_2_date"],
              more_than_one_med)
)

# Print the summary
return(summary_df)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.475978ab-8d34-4631-aaac-c83c53a0562f"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
summary_statistics_by_HIV <- function(Wide_main_dataset) {

med_columns <- c("earliest_tirzepatide_date", 
                 "earliest_semaglutide_date", 
                 "earliest_metformin_date", 
                 "earliest_SGLT_2_date")

# Check if all required columns exist
required_columns <- c(med_columns, "ANY_HIV")

# Function to calculate summary for a given subset (HIV+ or HIV-)
calculate_summary <- function(df, hiv_status) {
    # Total number of people in this subset
    total_people <- nrow(df)
    
    # Medication counts per drug
    med_counts_per_drug <- sapply(med_columns, function(col) sum(!is.na(df[[col]])))
    
    # People with more than 1 medication
    med_counts <- rowSums(!is.na(df[, med_columns, drop = FALSE]))
    more_than_one_med <- sum(med_counts > 1)

    # Create summary table for this HIV group
    data.frame(
        HIV_Status = paste0("HIV_", hiv_status),
        Category = c("Total People", 
                     "Tirzepatide", 
                     "Semaglutide", 
                     "Metformin", 
                     "SGLT2", 
                     "People with >1 Medication"),
        Count = c(total_people, 
                  med_counts_per_drug["earliest_tirzepatide_date"],
                  med_counts_per_drug["earliest_semaglutide_date"],
                  med_counts_per_drug["earliest_metformin_date"],
                  med_counts_per_drug["earliest_SGLT_2_date"],
                  more_than_one_med)
    )
}

# Create summaries for HIV+ (ANY_HIV = 1) and HIV- (ANY_HIV = 0)
summary_hiv_1 <- calculate_summary(Wide_main_dataset[Wide_main_dataset$ANY_HIV == 1, ], "Positive")
summary_hiv_0 <- calculate_summary(Wide_main_dataset[Wide_main_dataset$ANY_HIV == 0, ], "Negative")

# Combine both summaries into one table
final_summary <- rbind(summary_hiv_0, summary_hiv_1)

# Print the final summary
return(final_summary)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.5b858e9d-2e51-4675-ab94-8446dc3dedd9"),
    Height_weight_wide=Input(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
table1 <- function(Wide_main_dataset, Height_weight_wide) {
 library(dplyr)

selected_patients <- Height_weight_wide %>%
  filter((weight_before_metformin == 1 & weight_after_metformin == 1) |
        (weight_before_tirzepatide == 1 & weight_after_tirzepatide == 1)|
        (weight_before_semaglutide == 1 & weight_after_semaglutide == 1) |
        (weight_before_SGLT_2 == 1 & weight_after_SGLT_2 == 1))

df <- selected_patients %>%
  left_join(Wide_main_dataset, by = "person_id") %>%
  distinct(person_id, .keep_all = TRUE) 

print(nrow(df))

  variables <- c(
    "Total Patients",
    "Sex - Female (%)",
    "Sex - Male (%)",
    "Mean Age (IQR)",
  "Asian Non-Hispanic",                                   
"Black or African American Non-Hispanic",                
"White Non-Hispanic",                                 
"Hispanic or Latino Any Race",                           
"Unknown",                                               
"American Indian or Alaska Native Non-Hispanic",         
"Native Hawaiian or Other Pacific Islander Non-Hispanic",
"Other Non-Hispanic",
    "Mean BMI (IQR)",
    "Mean MAX CCI (IQR)",
    "HIV Positive (%)",
    "COVID Positive (%)"
  )

  medication_groups <- c("Overall", "Tirzepatide", "Semaglutide", "Metformin", "SGLT2")

  empty_table1 <- data.frame(
    Variable = variables,
    matrix(NA, nrow = length(variables), ncol = length(medication_groups))
  )

  colnames(empty_table1)[-1] <- medication_groups

  overall_data <- df %>% mutate(had_COVID = ifelse(is.na(COVID_first_poslab_or_diagnosis_date), 0, 1))

  empty_table1[1, 2] <- nrow(overall_data)

med_groups <- list(
  Tirzepatide = (df$weight_before_tirzepatide == 1 & df$weight_after_tirzepatide == 1),
  Semaglutide = (df$weight_before_semaglutide == 1 & df$weight_after_semaglutide == 1),
  Metformin   = (df$weight_before_metformin == 1 & df$weight_after_metformin == 1),
  SGLT2       = (df$weight_before_SGLT_2 == 1 & df$weight_after_SGLT_2 == 1)
)
  for (i in 1:4) {
    empty_table1[1, 2+i] <- sum(med_groups[i][[1]])  
  }

  female_counts <- sapply(med_groups, function(filter) {
    sum(df[filter, "sex"] == "FEMALE", na.rm = TRUE)
  })
  female_percentages <- round(100 * female_counts / sapply(med_groups, function(filter) sum(filter)), 1)

  male_counts <- sapply(med_groups, function(filter) {
    sum(df[filter, "sex"] == "MALE", na.rm = TRUE)
  })
  male_percentages <- round(100 * male_counts / sapply(med_groups, function(filter) sum(filter)), 1)

  empty_table1[2, 3:6] <- paste(female_counts, " (", female_percentages, "%)", sep = "")
  empty_table1[3, 3:6] <- paste(male_counts, " (", male_percentages, "%)", sep = "")

  female_count_overall <- sum(overall_data$sex == "FEMALE", na.rm = TRUE)
  female_percentage_overall <- round(100 * female_count_overall / nrow(overall_data), 1)

  male_count_overall <- sum(overall_data$sex == "MALE", na.rm = TRUE)
  male_percentage_overall <- round(100 * male_count_overall / nrow(overall_data), 1)

  empty_table1[2, 2] <- paste(female_count_overall, " (", female_percentage_overall, "%)", sep = "")
  empty_table1[3, 2] <- paste(male_count_overall, " (", male_percentage_overall, "%)", sep = "")

  mean_age <- sapply(med_groups, function(filter) {
    age_data <- df[filter, "current_age"]
    paste0(round(mean(age_data, na.rm = TRUE), 1), " (", round(quantile(age_data, 0.25, na.rm = TRUE), 1), 
           "-", round(quantile(age_data, 0.75, na.rm = TRUE), 1), ")")
  })
  empty_table1[4, 3:6] <- mean_age

  mean_age_overall <- round(mean(overall_data$current_age, na.rm = TRUE), 1)
  age_q1_overall <- round(quantile(overall_data$current_age, 0.25, na.rm = TRUE), 1)
  age_q3_overall <- round(quantile(overall_data$current_age, 0.75, na.rm = TRUE), 1)
  empty_table1[4, 2] <- paste0(mean_age_overall, " (", age_q1_overall, "-", age_q3_overall, ")")

  race_ethnicity_levels <- unique(df$race_ethnicity)
  print(race_ethnicity_levels)
  race_ethnicity_rows <- length(race_ethnicity_levels)

  for (i in 1:race_ethnicity_rows) {
    race_ethnicity_counts <- sapply(med_groups, function(filter) {
      sum(df[filter, "race_ethnicity"] == race_ethnicity_levels[i], na.rm = TRUE)
    })

    race_count_overall <- sum(overall_data$race_ethnicity == race_ethnicity_levels[i], na.rm = TRUE)
    race_percentage_overall <- round(100 * race_count_overall / nrow(overall_data), 1)

    race_ethnicity_percentages <- round(100 * race_ethnicity_counts / sapply(med_groups, function(filter) sum(filter)), 1)
    empty_table1[4 + i, 3:6] <- paste(race_ethnicity_counts, " (", race_ethnicity_percentages, "%)", sep = "")
    empty_table1[4 + i, 2] <- paste(race_count_overall, " (", race_percentage_overall, "%)", sep = "")
  }
  
  bmi_values <- sapply(med_groups, function(filter) {
    bmi_data <- df[filter, "BMI_max_observed_or_calculated"]
    paste0(round(mean(bmi_data, na.rm = TRUE), 1), " (", round(quantile(bmi_data, 0.25, na.rm = TRUE), 1), 
           "-", round(quantile(bmi_data, 0.75, na.rm = TRUE), 1), ")")
  })
  empty_table1[5 + race_ethnicity_rows,3:6] <- bmi_values

  bmi_values_overall <- round(mean(overall_data$BMI_max_observed_or_calculated, na.rm = TRUE), 1)
  bmi_q1_overall <- round(quantile(overall_data$BMI_max_observed_or_calculated, 0.25, na.rm = TRUE), 1)
  bmi_q3_overall <- round(quantile(overall_data$BMI_max_observed_or_calculated, 0.75, na.rm = TRUE), 1)
  empty_table1[5 + race_ethnicity_rows, 2] <- paste0(bmi_values_overall, " (", bmi_q1_overall, "-", bmi_q3_overall, ")")

  max_cci_values <- sapply(med_groups, function(filter) {
    max_cci_data <- df[filter, "MAX_CCI"]
    paste0(round(mean(max_cci_data, na.rm = TRUE), 1), " (", round(quantile(max_cci_data, 0.25, na.rm = TRUE), 1), 
           "-", round(quantile(max_cci_data, 0.75, na.rm = TRUE), 1), ")")
  })
  empty_table1[6 + race_ethnicity_rows, 3:6] <- max_cci_values

  max_cci_values_overall <- round(mean(overall_data$MAX_CCI, na.rm = TRUE), 1)
  max_cci_q1_overall <- round(quantile(overall_data$MAX_CCI, 0.25, na.rm = TRUE), 1)
  max_cci_q3_overall <- round(quantile(overall_data$MAX_CCI, 0.75, na.rm = TRUE), 1)
  empty_table1[6 + race_ethnicity_rows, 2] <- paste0(max_cci_values_overall, " (", max_cci_q1_overall, "-", max_cci_q3_overall, ")")

  hiv_positive <- sapply(med_groups, function(filter) {
    hiv_data <- df[filter, "ANY_HIV"]
    count <- sum(hiv_data == 1, na.rm = TRUE)
    percent <- round(100 * count / length(hiv_data), 1)
    paste0(count, " (", percent, "%)")
  })
  empty_table1[7 + race_ethnicity_rows, 3:6] <- hiv_positive

  hiv_count_overall <- sum(overall_data$ANY_HIV == 1, na.rm = TRUE)
  hiv_percentage_overall <- round(100 * hiv_count_overall / nrow(overall_data), 1)
  empty_table1[7 + race_ethnicity_rows, 2] <- paste0(hiv_count_overall, " (", hiv_percentage_overall, "%)")

  covid_positive <- sapply(med_groups, function(filter) {
    covid_data <- overall_data[filter, "had_COVID"]
    count <- sum(covid_data == 1, na.rm = TRUE)
    percent <- round(100 * count / length(covid_data), 1)
    paste0(count, " (", percent, "%)")
  })
  empty_table1[8 + race_ethnicity_rows, 3:6] <- covid_positive

  covid_count_overall <- sum(overall_data$had_COVID == 1, na.rm = TRUE)
  covid_percentage_overall <- round(100 * covid_count_overall / nrow(overall_data), 1)
  empty_table1[8 + race_ethnicity_rows, 2] <- paste0(covid_count_overall, " (", covid_percentage_overall, "%)")

  return(empty_table1)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.85990342-5082-4e6f-a9b1-840d6c0875b4"),
    prop_score_tir_met_data=Input(rid="ri.foundry.main.dataset.ce371779-d815-4a32-a4ae-bb168518f19f")
)
tir_effect_model <- function(prop_score_tir_met_data) {
    library(dplyr)
    library(ggplot2)
    library(lme4)
    library(splines2)

data <- prop_score_tir_met_data %>% filter(is.na(avg_weight)== F)

summary <- data %>% 
mutate(med = ifelse(med == 0,"met","tir"),
avg_weight = as.numeric(avg_weight)) %>% 
group_by(med) %>% 
summarize(
    mean_weight = mean(avg_weight),
    median_weight = median(avg_weight),
    min_weight = min(avg_weight),
    max_weight = max(avg_weight)
)
print(summary)

data$relative_time <- with(data, ifelse(med == 1 & !is.na(earliest_tirzepatide_date),
                                        as.numeric((date - earliest_tirzepatide_date) / 30),
                                 ifelse(med == 0 & !is.na(earliest_metformin_date),
                                        as.numeric((date - earliest_metformin_date) / 30), 
                                        NA))) 
                                        

data <- data %>% filter(relative_time <=12 & relative_time >=-12) # goes back to max 12 months ago

data$relative_time <- as.numeric(data$relative_time)
data$med <- as.factor(data$med)

data$spline_term_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))

model <- lmer(avg_weight ~ 
                med * relative_time  + 
                spline_term_0 + 
                spline_term_3 + 
                spline_term_6 + 
                (1 | person_id/subclass),  
              data = data)

print(summary(model))

coef_summary <- summary(model)$coefficients

print(coef_summary)
print(rownames(coef_summary))
print(coef_summary[, 1])
conf_intervals <- confint(model, level = 0.95,method = "Wald")
print(conf_intervals[,1])
print(conf_intervals[,2])

coef_df <- data.frame(
  Coefficient = rownames(coef_summary),
  Estimate = coef_summary[, 1],
  `CI Lower` = conf_intervals[4:10, 1],
  `CI Upper` = conf_intervals[4:10, 2]
)

new_data <- expand.grid(
  person_id = 1, 
  subclass = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1), 
  med = c(0,1)             
) %>% 
mutate(
    person_id = ifelse(med ==0, person_id, 2)
) %>% 
mutate(
    med= as.factor(med)
)

new_data$spline_term_0 <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_3 <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_6 <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))

new_data$med = as.factor(new_data$med)
new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

new_data <- new_data %>%
  mutate(
    med_label = ifelse(med == "1", "Tir", "Met")
  )

new_data_summary <- new_data %>%
  group_by(relative_time, med_label) %>%
  summarize(mean_fitted = mean(fitted_values, na.rm = TRUE), .groups = 'drop')

p <- ggplot(new_data_summary, aes(x = relative_time, y = mean_fitted, color = med_label)) +
  geom_line(size = 1.2) +
  labs(
    title = "Smoothed Fitted Trends for Body Weight Over Time",
    x = "Relative Time (Months since Treatment Start)",
    y = "Fitted Body Weight",
    color = "Med"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  ) +
  scale_color_manual(values = c("tir" = "blue", "Met" = "green"))

print(p)

return(coef_df)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.a880873e-8877-452a-8574-5185ce839414"),
    prop_score_tir_met_controlled_covid_v0=Input(rid="ri.foundry.main.dataset.4380b7cd-031f-41eb-b756-f542777cb4c1")
)
tir_effect_model_controlled_covid <- function(prop_score_tir_met_controlled_covid_v0) {
  library(dplyr)
  library(ggplot2)
  library(lme4)
  library(splines2)

  data <- prop_score_tir_met_controlled_covid_data %>% 
    filter(!is.na(avg_weight)) %>% 
    mutate(
      COVID_status = ifelse(
        med == 0 & COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date, "after_covid",
        ifelse(med == 1 & COVID_first_poslab_or_diagnosis_date <= earliest_tirzepatide_date, "after_covid", "before_covid")
      ),
      COVID_status = factor(COVID_status, levels = c("before_covid", "after_covid"))
    )

  summary <- data %>% 
    mutate(med = ifelse(med == 0, "met", "tir"), avg_weight = as.numeric(avg_weight)) %>%
    group_by(med) %>%
    summarize(
      mean_weight = mean(avg_weight),
      median_weight = median(avg_weight),
      min_weight = min(avg_weight),
      max_weight = max(avg_weight)
    )
  print(summary)

  data$relative_time <- with(data, ifelse(
    med == 1 & !is.na(earliest_tirzepatide_date),
    as.numeric((date - earliest_tirzepatide_date) / 30),
    ifelse(med == 0 & !is.na(earliest_metformin_date),
           as.numeric((date - earliest_metformin_date) / 30), 
           NA)
  ))

  data <- data %>% filter(relative_time <= 12 & relative_time >= -12)
  data$relative_time <- as.numeric(data$relative_time)
  data$med <- as.factor(data$med)

  spline_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = range(data$relative_time))
  spline_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = range(data$relative_time))
  spline_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = range(data$relative_time))

  colnames(spline_0) <- paste0("spline_term_0_", seq_len(ncol(spline_0)))
  colnames(spline_3) <- paste0("spline_term_3_", seq_len(ncol(spline_3)))
  colnames(spline_6) <- paste0("spline_term_6_", seq_len(ncol(spline_6)))

  data <- cbind(data, spline_0, spline_3, spline_6)

  model <- lmer(avg_weight ~ COVID_status + med * relative_time + 
                  spline_term_0_1 + spline_term_0_2 +
                  spline_term_3_1 + spline_term_3_2 +
                  spline_term_6_1 + spline_term_6_2 +
                  (1 | person_id/subclass), 
                data = data)
  print(summary(model))

  coef_summary <- summary(model)$coefficients
  conf_intervals <- confint(model, level = 0.95, method = "Wald")
  matching_rows <- intersect(rownames(conf_intervals), rownames(coef_summary))
  coef_df <- data.frame(
    Coefficient = matching_rows,
    Estimate = coef_summary[matching_rows, 1],
    `CI Lower` = conf_intervals[matching_rows, 1],
    `CI Upper` = conf_intervals[matching_rows, 2]
  )

  new_data <- expand.grid(
    person_id = 1,
    subclass = unique(data$subclass)[1],
    relative_time = seq(-12, 12, by = 1),
    med = c(0, 1),
    COVID_status = c("before_covid", "after_covid")
  ) %>%
    mutate(
      person_id = ifelse(med == 0 & COVID_status == "before_covid", person_id,
                         ifelse(med == 0 & COVID_status == "after_covid", 2,
                                ifelse(med == 1 & COVID_status == "before_covid", 3, 4))),
      med = as.factor(med),
      COVID_status = factor(COVID_status, levels = c("before_covid", "after_covid"))
    )

  spline_0_new <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = range(new_data$relative_time))
  spline_3_new <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = range(new_data$relative_time))
  spline_6_new <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = range(new_data$relative_time))

  colnames(spline_0_new) <- paste0("spline_term_0_", seq_len(ncol(spline_0_new)))
  colnames(spline_3_new) <- paste0("spline_term_3_", seq_len(ncol(spline_3_new)))
  colnames(spline_6_new) <- paste0("spline_term_6_", seq_len(ncol(spline_6_new)))

  new_data <- cbind(new_data, spline_0_new, spline_3_new, spline_6_new)

  fixed_formula <- as.formula(
    paste("~ COVID_status + med * relative_time +",
          paste(grep("^spline_term_", names(new_data), value = TRUE), collapse = " + "))
  )

  X <- model.matrix(fixed_formula, data = new_data)
  betas <- fixef(model)
  vcov_matrix <- as.matrix(vcov(model))

  missing_cols <- setdiff(names(betas), colnames(X))
  if (length(missing_cols) > 0) {
    X <- cbind(X, matrix(0, nrow = nrow(X), ncol = length(missing_cols),
                         dimnames = list(NULL, missing_cols)))
  }
  X <- X[, names(betas), drop = FALSE]

  new_data$fitted_values <- as.numeric(X %*% betas)
  XV <- X %*% vcov_matrix
  pred_se <- sqrt(rowSums(XV * X))
  new_data$conf_low <- new_data$fitted_values - 1.96 * pred_se
  new_data$conf_high <- new_data$fitted_values + 1.96 * pred_se

  new_data <- new_data %>%
    mutate(med_label = ifelse(med == "1", "tir", "Met"))
  
  new_data_summary <- new_data %>%
  group_by(relative_time, med_label) %>%
  summarize(mean_fitted = mean(fitted_values, na.rm = TRUE),mean_conf_low = mean(conf_low, na.rm=T),mean_conf_high = mean(conf_high, na.rm=T), .groups = 'drop')

  p <- ggplot(new_data_summary, aes(x = relative_time, y = mean_fitted, color = med_label, fill = med_label)) +
    geom_line(size = 1.2) +
    geom_ribbon(aes(ymin = mean_conf_low, ymax = mean_conf_high), alpha = 0.2, color = NA) +
    labs(
      title = "Predicted Body Weight with 95% CI",
      x = "Relative Time (Months since Treatment Start)",
      y = "Fitted Body Weight",
      color = "Medication",
      fill = "Medication"
    ) +
    theme_minimal() +
    theme(
      legend.position = "top",
      legend.title = element_text(size = 10),
      legend.text = element_text(size = 9)
    ) +
    scale_color_manual(values = c("tir" = "blue", "Met" = "green")) +
    scale_fill_manual(values = c("tir" = "blue", "Met" = "green"))

  print(p)
  print(coef_df)
  return(new_data_summary)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.6a7cff5b-86b7-4368-a187-4b17c6431e56"),
    prop_score_tir_met_female_hivN_data=Input(rid="ri.foundry.main.dataset.6a685889-efe6-4f77-b96a-62756685f4aa")
)
tir_effect_model_female_hivN <- function(prop_score_tir_met_female_hivN_data) {
    library(dplyr)
    library(ggplot2)
    library(lme4)
    library(splines2)

data <- prop_score_tir_met_female_hivN_data %>% filter(is.na(avg_weight)== F) %>% 
mutate(
    COVID_status = ifelse(
        med ==0 & COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date, "after_covid",
        ifelse(med ==1 & COVID_first_poslab_or_diagnosis_date <= earliest_tirzepatide_date, "after_covid","before_covid")
    )
) %>% 
mutate(
    COVID_status = factor(COVID_status, levels = c("before_covid","after_covid"))
)

summary <- data %>% 
mutate(med = ifelse(med == 0,"met","tir"),
avg_weight = as.numeric(avg_weight)) %>% 
group_by(med) %>% 
summarize(
    mean_weight = mean(avg_weight),
    median_weight = median(avg_weight),
    min_weight = min(avg_weight),
    max_weight = max(avg_weight)
)
print(summary)

data$relative_time <- with(data, ifelse(med == 1 & !is.na(earliest_tirzepatide_date),
                                        as.numeric((date - earliest_tirzepatide_date) / 30),
                                 ifelse(med == 0 & !is.na(earliest_metformin_date),
                                        as.numeric((date - earliest_metformin_date) / 30), 
                                        NA))) 
                                        

data <- data %>% filter(relative_time <=12 & relative_time >=-12) # goes back to max 12 months ago

data$relative_time <- as.numeric(data$relative_time)
data$med <- as.factor(data$med)

data$spline_term_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))

model <- lmer(avg_weight ~ 
                COVID_status + 
                med * relative_time  + 
                spline_term_0 + 
                spline_term_3 +  
                spline_term_6 + 
                (1 | person_id/subclass), 
              data = data)

print(summary(model))

coef_summary <- summary(model)$coefficients

print(coef_summary)
print(rownames(coef_summary))
print(coef_summary[, 1])
conf_intervals <- confint(model, level = 0.95,method = "Wald")
print(conf_intervals[,1])
print(conf_intervals[,2])

coef_df <- data.frame(
  Coefficient = rownames(coef_summary),
  Estimate = coef_summary[, 1],
  `CI Lower` = conf_intervals[4:11, 1],
  `CI Upper` = conf_intervals[4:11, 2]
)

new_data <- expand.grid(
  person_id = 1, 
  subclass = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1), 
  med = c(0,1),       
  COVID_status = c("before_covid","after_covid")
) %>% 
mutate(
    person_id = ifelse(med ==0, person_id, 2)
) %>% 
mutate(
    med= as.factor(med)
)

new_data$spline_term_0 <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_3 <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_6 <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))

new_data$med = as.factor(new_data$med)
new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

new_data <- new_data %>%
  mutate(
    med_label = ifelse(med == "1", "Tir", "Met")
  )

p <- ggplot(new_data, aes(x = relative_time, y = fitted_values, color = med_label)) +
  geom_line(size = 1) +
  labs(
    title = "Fitted Trends for Body Weight Over Time (female * HIV-)",
    x = "Relative Time (Months since Treatment Start)",
    y = "Fitted Body Weight",
    color = "Med"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  ) +
  scale_color_manual(values = c("Tir" = "blue", "Met" = "green"))

print(p)

return(coef_df)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.a4b3619a-6e07-4b8e-bd39-d2d15a83e6dc"),
    prop_score_tir_met_female_hivP_data=Input(rid="ri.foundry.main.dataset.27446357-434c-4195-bb3e-5ef54a80f81d")
)
tir_effect_model_female_hivP <- function(prop_score_tir_met_female_hivP_data) {
    library(dplyr)
    library(ggplot2)
    library(lme4)
    library(splines2)

# filter out sglt and met gropus
data <- prop_score_tir_met_female_hivP_data %>% filter(is.na(avg_weight)== F) %>% 
mutate(
    COVID_status = ifelse(
        med ==0 & COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date, "after_covid",
        ifelse(med ==1 & COVID_first_poslab_or_diagnosis_date <= earliest_tirzepatide_date, "after_covid","before_covid")
    )
) %>% 
mutate(
    COVID_status = factor(COVID_status, levels = c("before_covid","after_covid"))
)

summary <- data %>% 
mutate(med = ifelse(med == 0,"met","tir"),
avg_weight = as.numeric(avg_weight)) %>% 
group_by(med) %>% 
summarize(
    mean_weight = mean(avg_weight),
    median_weight = median(avg_weight),
    min_weight = min(avg_weight),
    max_weight = max(avg_weight)
)
print(summary)

# Create relative time variable for both sglt and met groups
data$relative_time <- with(data, ifelse(med == 1 & !is.na(earliest_tirzepatide_date),
                                        as.numeric((date - earliest_tirzepatide_date) / 30),
                                 ifelse(med == 0 & !is.na(earliest_metformin_date),
                                        as.numeric((date - earliest_metformin_date) / 30), 
                                        NA))) 
                                        

# Select longitudinal data 12 months before the treatment started
data <- data %>% filter(relative_time <=12 & relative_time >=-12) # goes back to max 12 months ago

# Ensure  relative_time are correctly formatted
data$relative_time <- as.numeric(data$relative_time)
data$med <- as.factor(data$med)

# Create spline terms to test for changes in effect over time
# Capture changes at 3 and 6 months (3*30 and 6*30 days)
data$spline_term_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))

# Mixed-effects model to assess changes in body weight after medicine started
model <- lmer(avg_weight ~ 
                COVID_status + 
                med * relative_time  +  # Interaction between med and relative time
                spline_term_0 + 
                spline_term_3 +  # Spline term for change at 3 months
                spline_term_6 +  # Spline term for change at 6 months
                (1 | person_id/subclass),  # Random effects for person_id and subclass
              data = data)

# Print the model summary
print(summary(model))

# Extract coefficients and 95% CI
coef_summary <- summary(model)$coefficients

print(coef_summary)
print(rownames(coef_summary))
print(coef_summary[, 1])
# Calculate the 95% confidence intervals using confint()
conf_intervals <- confint(model, level = 0.95,method = "Wald")
print(conf_intervals[,1])
print(conf_intervals[,2])

# Combine coefficient estimates with their CI
coef_df <- data.frame(
  Coefficient = rownames(coef_summary),
  Estimate = coef_summary[, 1],
  `CI Lower` = conf_intervals[4:11, 1],
  `CI Upper` = conf_intervals[4:11, 2]
)

# Print fitted models
# Step 1: Create a new dataset for predictions
# Generate a sequence of relative times for plotting
new_data <- expand.grid(
  person_id = 1,  # Example: using one ID for illustration
  subclass = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1), # From -12 months to +12 months
  med = c(0,1),             # Both meds
  COVID_status = c("before_covid","after_covid")
) %>% 
mutate(
    person_id = ifelse(med ==0, person_id, 2)
) %>% 
mutate(
    med= as.factor(med)
)

# Capture changes at 3 and 6 months (3*30 and 6*30 days)
new_data$spline_term_0 <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_3 <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_6 <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))

# Step 2: Predict the fitted values from the model
new_data$med = as.factor(new_data$med)
new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

# Step 3: Add categorical labels for clarity
new_data <- new_data %>%
  mutate(
    med_label = ifelse(med == "1", "Tir", "Met")
  )

# Step 4: Plot the results
p <- ggplot(new_data, aes(x = relative_time, y = fitted_values, color = med_label)) +
  geom_line(size = 1) +
  labs(
    title = "Fitted Trends for Body Weight Over Time (female * HIV+)",
    x = "Relative Time (Months since Treatment Start)",
    y = "Fitted Body Weight",
    color = "Med"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  ) +
  scale_color_manual(values = c("Tir" = "blue", "Met" = "green"))

# Print the exploratory picture
#p <- ggplot(data, aes(visit_start_date, avg_weight, col = factor(person_id))) + geom_line() + labs(x = "visit_start_date", y = "avg_weight", col = "person_id") + theme(legend.position = "none") + facet_wrap (~race_ethnicity+age_group)

print(p)

return(coef_df)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.a048aa6f-ac42-4e30-a0e0-e244b513620d"),
    prop_score_tir_met_male_hivN_data=Input(rid="ri.foundry.main.dataset.3b99dc79-6da7-4d96-a590-13b16bb07578")
)
tir_effect_model_male_hivN <- function(prop_score_tir_met_male_hivN_data) {
    library(dplyr)
    library(ggplot2)
    library(lme4)
    library(splines2)

data <- prop_score_tir_met_male_hivN_data %>% filter(is.na(avg_weight)== F) %>% 
mutate(
    COVID_status = ifelse(
        med ==0 & COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date, "after_covid",
        ifelse(med ==1 & COVID_first_poslab_or_diagnosis_date <= earliest_tirzepatide_date, "after_covid","before_covid")
    )
) %>% 
mutate(
    COVID_status = factor(COVID_status, levels = c("before_covid","after_covid"))
)

summary <- data %>% 
mutate(med = ifelse(med == 0,"met","tir"),
avg_weight = as.numeric(avg_weight)) %>% 
group_by(med) %>% 
summarize(
    mean_weight = mean(avg_weight),
    median_weight = median(avg_weight),
    min_weight = min(avg_weight),
    max_weight = max(avg_weight)
)
print(summary)

data$relative_time <- with(data, ifelse(med == 1 & !is.na(earliest_tirzepatide_date),
                                        as.numeric((date - earliest_tirzepatide_date) / 30),
                                 ifelse(med == 0 & !is.na(earliest_metformin_date),
                                        as.numeric((date - earliest_metformin_date) / 30), 
                                        NA))) 
                                        

data <- data %>% filter(relative_time <=12 & relative_time >=-12) # goes back to max 12 months ago

data$relative_time <- as.numeric(data$relative_time)
data$med <- as.factor(data$med)

data$spline_term_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))

model <- lmer(avg_weight ~ 
                COVID_status + 
                med * relative_time  +  
                spline_term_0 + 
                spline_term_3 + 
                spline_term_6 +
                (1 | person_id/subclass), 
              data = data)

print(summary(model))

coef_summary <- summary(model)$coefficients

print(coef_summary)
print(rownames(coef_summary))
print(coef_summary[, 1])
conf_intervals <- confint(model, level = 0.95,method = "Wald")
print(conf_intervals[,1])
print(conf_intervals[,2])

coef_df <- data.frame(
  Coefficient = rownames(coef_summary),
  Estimate = coef_summary[, 1],
  `CI Lower` = conf_intervals[4:11, 1],
  `CI Upper` = conf_intervals[4:11, 2]
)

new_data <- expand.grid(
  person_id = 1,  
  subclass = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1), 
  med = c(0,1), 
  COVID_status = c("before_covid","after_covid")
) %>% 
mutate(
    person_id = ifelse(med ==0, person_id, 2)
) %>% 
mutate(
    med= as.factor(med)
)

new_data$spline_term_0 <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_3 <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_6 <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))

new_data$med = as.factor(new_data$med)
new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

new_data <- new_data %>%
  mutate(
    med_label = ifelse(med == "1", "Tir", "Met")
  )

p <- ggplot(new_data, aes(x = relative_time, y = fitted_values, color = med_label)) +
  geom_line(size = 1) +
  labs(
    title = "Fitted Trends for Body Weight Over Time (male * HIV-)",
    x = "Relative Time (Months since Treatment Start)",
    y = "Fitted Body Weight",
    color = "Med"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  ) +
  scale_color_manual(values = c("Tir" = "blue", "Met" = "green"))

print(p)

return(coef_df)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.ec452443-3558-49de-8bdb-818c9f58af3d"),
    prop_score_tir_met_male_hivP_data=Input(rid="ri.foundry.main.dataset.db8f8ff1-69cf-493e-828d-eb4bd7450ff4")
)
tir_effect_model_male_hivP <- function(prop_score_tir_met_male_hivP_data) {
    library(dplyr)
    library(ggplot2)
    library(lme4)
    library(splines2)

data <- prop_score_tir_met_male_hivP_data %>% filter(is.na(avg_weight)== F) %>% 
mutate(
    COVID_status = ifelse(
        med ==0 & COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date, "after_covid",
        ifelse(med ==1 & COVID_first_poslab_or_diagnosis_date <= earliest_tirzepatide_date, "after_covid","before_covid")
    )
) %>% 
mutate(
    COVID_status = factor(COVID_status, levels = c("before_covid","after_covid"))
)

summary <- data %>% 
mutate(med = ifelse(med == 0,"met","tir"),
avg_weight = as.numeric(avg_weight)) %>% 
group_by(med) %>% 
summarize(
    mean_weight = mean(avg_weight),
    median_weight = median(avg_weight),
    min_weight = min(avg_weight),
    max_weight = max(avg_weight)
)
print(summary)

data$relative_time <- with(data, ifelse(med == 1 & !is.na(earliest_tirzepatide_date),
                                        as.numeric((date - earliest_tirzepatide_date) / 30),
                                 ifelse(med == 0 & !is.na(earliest_metformin_date),
                                        as.numeric((date - earliest_metformin_date) / 30), 
                                        NA))) 
                                        

data <- data %>% filter(relative_time <=12 & relative_time >=-12) # goes back to max 12 months ago

data$relative_time <- as.numeric(data$relative_time)
data$med <- as.factor(data$med)

data$spline_term_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))

model <- lmer(avg_weight ~ 
                COVID_status + 
                med * relative_time  + 
                spline_term_0 + 
                spline_term_3 +  
                spline_term_6 + 
                (1 | person_id/subclass), 
              data = data)

print(summary(model))

coef_summary <- summary(model)$coefficients

print(coef_summary)
print(rownames(coef_summary))
print(coef_summary[, 1])
conf_intervals <- confint(model, level = 0.95,method = "Wald")
print(conf_intervals[,1])
print(conf_intervals[,2])

coef_df <- data.frame(
  Coefficient = rownames(coef_summary),
  Estimate = coef_summary[, 1],
  `CI Lower` = conf_intervals[4:11, 1],
  `CI Upper` = conf_intervals[4:11, 2]
)

new_data <- expand.grid(
  person_id = 1, 
  subclass = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1), 
  med = c(0,1),            
  COVID_status = c("before_covid","after_covid")
) %>% 
mutate(
    person_id = ifelse(med ==0, person_id, 2)
) %>% 
mutate(
    med= as.factor(med),
    COVID_status = as.factor(COVID_status)
)

new_data$spline_term_0 <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_3 <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_6 <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))

new_data$med = as.factor(new_data$med)
new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

new_data <- new_data %>%
  mutate(
    med_label = ifelse(med == "1", "Tir", "Met")
  )

p <- ggplot(new_data, aes(x = relative_time, y = fitted_values, color = med_label)) +
  geom_line(size = 1) +
  labs(
    title = "Fitted Trends for Body Weight Over Time (male * HIV+)",
    x = "Relative Time (Months since Treatment Start)",
    y = "Fitted Body Weight",
    color = "Med"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  ) +
  scale_color_manual(values = c("Tir" = "blue", "Met" = "green"))

print(p)

return(coef_df)

}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.485d542b-231e-4f86-8260-1e1c4a381d89"),
    prop_score_tir_met_controlled_covid_v0=Input(rid="ri.foundry.main.dataset.4380b7cd-031f-41eb-b756-f542777cb4c1")
)
tir_effect_model_stratified_after_covid <- function(prop_score_tir_met_controlled_covid_v0) {
      library(dplyr)
    library(ggplot2)
    library(lme4)
    library(splines2)

data <- prop_score_tir_met_controlled_covid_data %>% filter(is.na(avg_weight)== F) %>% 
mutate(
    COVID_status = ifelse(
        med ==0 & COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date, "after_covid",
        ifelse(med ==1 & COVID_first_poslab_or_diagnosis_date <= earliest_tirzepatide_date, "after_covid","before_covid")
    )
) %>% 
filter(
    COVID_status == "after_covid"
)

summary <- data %>% 
mutate(med = ifelse(med == 0,"met","tir"),
avg_weight = as.numeric(avg_weight)) %>% 
group_by(med) %>% 
summarize(
    mean_weight = mean(avg_weight),
    median_weight = median(avg_weight),
    min_weight = min(avg_weight),
    max_weight = max(avg_weight)
)
print(summary)

data$relative_time <- with(data, ifelse(med == 1 & !is.na(earliest_semaglutide_date),
                                        as.numeric((date - earliest_semaglutide_date) / 30),
                                 ifelse(med == 0 & !is.na(earliest_metformin_date),
                                        as.numeric((date - earliest_metformin_date) / 30), 
                                        NA))) 
                                        

data <- data %>% filter(relative_time <=12 & relative_time >=-12) # goes back to max 12 months ago

data$relative_time <- as.numeric(data$relative_time)
data$med <- as.factor(data$med)

data$spline_term_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))

model <- lmer(avg_weight ~ 
                med * relative_time  + 
                spline_term_0 + 
                spline_term_3 +  
                spline_term_6 +  
                (1 | person_id/subclass),  
              data = data)

print(summary(model))

coef_summary <- summary(model)$coefficients

print(coef_summary)
print(rownames(coef_summary))
print(coef_summary[, 1])
conf_intervals <- confint(model, level = 0.95,method = "Wald")
print(conf_intervals[,1])
print(conf_intervals[,2])

coef_df <- data.frame(
  Coefficient = rownames(coef_summary),
  Estimate = coef_summary[, 1],
  `CI Lower` = conf_intervals[4:10, 1],
  `CI Upper` = conf_intervals[4:10, 2]
)

new_data <- expand.grid(
  person_id = 1,  
  subclass = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1), 
  med = c(0,1)
) %>% 
mutate(
    person_id = ifelse(med ==0,1,2)
) %>% 
mutate(
    med= as.factor(med))

new_data$spline_term_0 <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_3 <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_6 <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))

new_data$med = as.factor(new_data$med)
new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

new_data <- new_data %>%
  mutate(
    med_label = ifelse(med == "1", "tir", "Met")
  )

new_data_summary <- new_data %>%
  group_by(relative_time, med_label) %>%
  summarize(mean_fitted = mean(fitted_values, na.rm = TRUE), .groups = 'drop')

p <- ggplot(new_data_summary, aes(x = relative_time, y = mean_fitted, color = med_label)) +
  geom_line(size = 1.2) +
  labs(
    title = "Smoothed Fitted Trends for Body Weight Over Time",
    x = "Relative Time (Months since Treatment Start)",
    y = "Fitted Body Weight",
    color = "Med"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  ) +
  scale_color_manual(values = c("tir" = "blue", "Met" = "green"))

print(p)

return(coef_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.d42400c4-862d-4f8a-a927-9bbdc4bf2fad"),
    prop_score_tir_met_controlled_covid_v0=Input(rid="ri.foundry.main.dataset.4380b7cd-031f-41eb-b756-f542777cb4c1")
)
tir_effect_model_stratified_before_covid <- function(prop_score_tir_met_controlled_covid_v0) {
      library(dplyr)
    library(ggplot2)
    library(lme4)
    library(splines2)

data <- prop_score_tir_met_controlled_covid_data %>% filter(is.na(avg_weight)== F) %>% 
mutate(
    COVID_status = ifelse(
        med ==0 & COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date, "after_covid",
        ifelse(med ==1 & COVID_first_poslab_or_diagnosis_date <= earliest_tirzepatide_date, "after_covid","before_covid")
    )
) %>% 
filter(
    COVID_status == "before_covid"
)

summary <- data %>% 
mutate(med = ifelse(med == 0,"met","tir"),
avg_weight = as.numeric(avg_weight)) %>% 
group_by(med) %>% 
summarize(
    mean_weight = mean(avg_weight),
    median_weight = median(avg_weight),
    min_weight = min(avg_weight),
    max_weight = max(avg_weight)
)
print(summary)

data$relative_time <- with(data, ifelse(med == 1 & !is.na(earliest_semaglutide_date),
                                        as.numeric((date - earliest_semaglutide_date) / 30),
                                 ifelse(med == 0 & !is.na(earliest_metformin_date),
                                        as.numeric((date - earliest_metformin_date) / 30), 
                                        NA))) 
                                        

data <- data %>% filter(relative_time <=12 & relative_time >=-12) # goes back to max 12 months ago

data$relative_time <- as.numeric(data$relative_time)
data$med <- as.factor(data$med)

data$spline_term_0 <- bSpline(data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_3 <- bSpline(data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))
data$spline_term_6 <- bSpline(data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(data$relative_time, na.rm = TRUE), max(data$relative_time, na.rm = TRUE)))

model <- lmer(avg_weight ~ 
                med * relative_time  +  
                spline_term_0 + 
                spline_term_3 +  
                spline_term_6 +  
                (1 | person_id/subclass), 
              data = data)

print(summary(model))

coef_summary <- summary(model)$coefficients

print(coef_summary)
print(rownames(coef_summary))
print(coef_summary[, 1])
conf_intervals <- confint(model, level = 0.95,method = "Wald")
print(conf_intervals[,1])
print(conf_intervals[,2])

coef_df <- data.frame(
  Coefficient = rownames(coef_summary),
  Estimate = coef_summary[, 1],
  `CI Lower` = conf_intervals[4:10, 1],
  `CI Upper` = conf_intervals[4:10, 2]
)

new_data <- expand.grid(
  person_id = 1, 
  subclass = unique(data$subclass)[1],
  relative_time = seq(-12, 12, by = 1), 
  med = c(0,1)
) %>% 
mutate(
    person_id = ifelse(med ==0,1,2)
) %>% 
mutate(
    med= as.factor(med))

new_data$spline_term_0 <- bSpline(new_data$relative_time, knots = 0, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_3 <- bSpline(new_data$relative_time, knots = 3, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))
new_data$spline_term_6 <- bSpline(new_data$relative_time, knots = 6, degree = 1, Boundary.knots = c(min(new_data$relative_time, na.rm = TRUE), max(new_data$relative_time, na.rm = TRUE)))

new_data$med = as.factor(new_data$med)
new_data$fitted_values <- predict(model, newdata = new_data, re.form = NA)

new_data <- new_data %>%
  mutate(
    med_label = ifelse(med == "1", "tir", "Met")
  )

new_data_summary <- new_data %>%
  group_by(relative_time, med_label) %>%
  summarize(mean_fitted = mean(fitted_values, na.rm = TRUE), .groups = 'drop')

p <- ggplot(new_data_summary, aes(x = relative_time, y = mean_fitted, color = med_label)) +
  geom_line(size = 1.2) +
  labs(
    title = "Smoothed Fitted Trends for Body Weight Over Time",
    x = "Relative Time (Months since Treatment Start)",
    y = "Fitted Body Weight",
    color = "Med"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  ) +
  scale_color_manual(values = c("tir" = "blue", "Met" = "green"))

print(p)

return(coef_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.b706f6b4-2278-45f7-aa3f-6b9e6473ec02"),
    Tir_nr=Input(rid="ri.foundry.main.dataset.9abfb9fb-b17c-4611-91f8-49e9fc377b3e"),
    tir_joined_data=Input(rid="ri.foundry.main.dataset.1682ff0d-f5e6-426a-9e5f-3f66c4403fe5")
)
tir_responder_flag <- function(Tir_nr, tir_joined_data) {
  library(dplyr)
  library(tidyr)
  
  joined <- tir_joined_data
  med_data <- Tir_nr %>% mutate(start_date = earliest_tirzepatide_date)

  compute_response <- function(df, months) {
    target_day <- months * 30.44
    response_df <- df %>%
      filter(between(days_from_start, -365, 365)) %>%
      group_by(person_id) %>%
      summarise(
        before_weight = avg_weight[which.max(date[days_from_start <= 0])],
        after_weight = avg_weight[which.min(abs(days_from_start - target_day))],
        .groups = "drop"
      ) %>%
      mutate(
        !!paste0("month", months, "_responder") := (after_weight - before_weight)/before_weight * 100 <= -5
      ) %>%
      select(person_id, ends_with("_responder"))
    
    return(response_df)
  }

  responses <- list(
    compute_response(joined, 3),
    compute_response(joined, 6),
    compute_response(joined, 12)
  )

  full_flags <- Reduce(function(x, y) full_join(x, y, by = "person_id"), responses)

  return(med_data %>% left_join(full_flags, by = "person_id"))
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.54bd0c95-a80d-4942-b772-052acb0f1820"),
    tir_responder_predict_flag=Input(rid="ri.foundry.main.dataset.08272c78-5029-4e20-83d0-e82036bcbd76")
)
tir_responder_model12 <- function(tir_responder_predict_flag) {
  library(tidyr)
  library(dplyr)
  library(forcats)

  
  tir_responder_predict_flag <- tir_responder_predict_flag %>%
    mutate(month12_nonresponder = ifelse(month12_responder == TRUE, 0, 1)) %>% 
    filter(sex %in% c("FEMALE", "MALE"), race_ethnicity !="Unknown") %>% 
    mutate(
        race_ethnicity = fct_relevel(race_ethnicity, "White Non-Hispanic"),
        CCI_cat = case_when(
            MAX_CCI >=1 & MAX_CCI <=2 ~ '1-2', 
            MAX_CCI >=3 & MAX_CCI <=5 ~ '3-5', 
            MAX_CCI > 5 ~ '>5',
            TRUE ~ '0'
        )
    ) %>% 
    mutate(
        CCI_cat = fct_relevel(CCI_cat, "0")
    )
  
  
  model <- glm(
    month12_nonresponder ~ sex + current_age + race_ethnicity + CCI_cat + ANY_HIV,
    data = tir_responder_predict_flag,
    family = binomial(link = "logit")
  )
  
  or <- exp(coef(model))
  ci <- exp(confint(model))
  print(or)
  print(ci)
  odds_ratio_df <- data.frame(
    term = names(or),
    OR = round(or, 3),
    CI_lower = round(ci[, 1], 3),
    CI_upper = round(ci[, 2], 3),
    row.names = NULL
  )
  
  return(odds_ratio_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.0fdf3cea-aa76-42aa-a095-2a0d206c1845"),
    tir_responder_predict_flag=Input(rid="ri.foundry.main.dataset.08272c78-5029-4e20-83d0-e82036bcbd76")
)
tir_responder_model3 <- function(tir_responder_predict_flag) {
  library(tidyr)
  library(dplyr)
  library(forcats)
  
  tir_responder_predict_flag <- tir_responder_predict_flag %>%
    mutate(month3_nonresponder = ifelse(month3_responder == TRUE, 0, 1)) %>% 
    filter(sex %in% c("FEMALE", "MALE"), race_ethnicity !="Unknown") %>% 
    mutate(
        race_ethnicity = fct_relevel(race_ethnicity, "White Non-Hispanic"),
        CCI_cat = case_when(
            MAX_CCI >=1 & MAX_CCI <=2 ~ '1-2', 
            MAX_CCI >=3 & MAX_CCI <=5 ~ '3-5', 
            MAX_CCI > 5 ~ '>5',
            TRUE ~ '0'
        )
    ) %>% 
    mutate(
        CCI_cat = fct_relevel(CCI_cat, "0")
    )
  
  model <- glm(
    month3_nonresponder ~ sex + current_age + race_ethnicity + CCI_cat + ANY_HIV,
    data = tir_responder_predict_flag,
    family = binomial(link = "logit")
  )
  
  or <- exp(coef(model))
  ci <- exp(confint(model))
  print(or)
  print(ci)
  odds_ratio_df <- data.frame(
    term = names(or),
    OR = round(or, 3),
    CI_lower = round(ci[, 1], 3),
    CI_upper = round(ci[, 2], 3),
    row.names = NULL
  )
  
  return(odds_ratio_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.2320ce15-050b-44d4-aadd-75acaff864a0"),
    tir_responder_predict_flag=Input(rid="ri.foundry.main.dataset.08272c78-5029-4e20-83d0-e82036bcbd76")
)
tir_responder_model6 <- function(tir_responder_predict_flag) {
  library(tidyr)
  library(dplyr)
    library(forcats)

  
  tir_responder_predict_flag <- tir_responder_predict_flag %>%
    mutate(month6_nonresponder = ifelse(month6_responder == TRUE, 0, 1)) %>% 
    filter(sex %in% c("FEMALE", "MALE"), race_ethnicity !="Unknown") %>% 
    mutate(
        race_ethnicity = fct_relevel(race_ethnicity, "White Non-Hispanic"),
        CCI_cat = case_when(
            MAX_CCI >=1 & MAX_CCI <=2 ~ '1-2', 
            MAX_CCI >=3 & MAX_CCI <=5 ~ '3-5', 
            MAX_CCI > 5 ~ '>5',
            TRUE ~ '0'
        )
    ) %>% 
    mutate(
        CCI_cat = fct_relevel(CCI_cat, "0")
    )
  
  model <- glm(
    month6_nonresponder ~ sex + current_age + race_ethnicity + CCI_cat + ANY_HIV,
    data = tir_responder_predict_flag,
    family = binomial(link = "logit")
  )
  
  or <- exp(coef(model))
  ci <- exp(confint(model))
  print(or)
  print(ci)
  odds_ratio_df <- data.frame(
    term = names(or),
    OR = round(or, 3),
    CI_lower = round(ci[, 1], 3),
    CI_upper = round(ci[, 2], 3),
    row.names = NULL
  )
  
  return(odds_ratio_df)
}

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.08272c78-5029-4e20-83d0-e82036bcbd76"),
    Tir_nr=Input(rid="ri.foundry.main.dataset.9abfb9fb-b17c-4611-91f8-49e9fc377b3e"),
    tir_joined_data=Input(rid="ri.foundry.main.dataset.1682ff0d-f5e6-426a-9e5f-3f66c4403fe5")
)
tir_responder_predict_flag <- function(Tir_nr, tir_joined_data) {
  library(dplyr)
  library(tidyr)

  joined <- tir_joined_data
  med_data <- Tir_nr %>% mutate(start_date = earliest_tirzepatide_date)

  compute_response_window <- function(df, months) {
    max_day <- months * 30.44
    df %>%
      filter(days_from_start >= 0, days_from_start <= max_day) %>%
      group_by(person_id) %>%
      summarise(
        min_weight = min(avg_weight[days_from_start <= max_day], na.rm = TRUE),
        last_weight = avg_weight[which.min(abs(days_from_start - 0))],
        .groups = "drop"
      ) %>%
      mutate(
        !!paste0("month", months, "_responder") :=
          (last_weight - min_weight) / last_weight >= 0.05
      ) %>%
      select(person_id, ends_with("_responder"))
  }

  responses <- list(
    compute_response_window(joined, 3),
    compute_response_window(joined, 6),
    compute_response_window(joined, 12)
  )

  full_flags <- Reduce(function(x, y) full_join(x, y, by = "person_id"), responses)

  result <- med_data %>% left_join(full_flags, by = "person_id")
  return(result)
}

