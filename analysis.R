# Portfolio adaptation of the original DS 3100 course analysis.
# Run from the repository root. Uses authorized local course data only.

library(tidyverse)
library(knitr)

seed <- 3100

train_path <- Sys.getenv("AR3_TRAIN", unset = "data/train.csv")
test_path <- Sys.getenv("AR3_TEST", unset = "data/test.csv")
if (!file.exists(train_path) || !file.exists(test_path)) {
  stop("Place your authorized course files in data/ as train.csv and test.csv (see data/README.md).")
}
train <- read.csv(train_path, stringsAsFactors = TRUE)
test <- read.csv(test_path, stringsAsFactors = TRUE)

balanced_accuracy <- function(actual, predicted) {
  (mean(predicted[actual == 1] == 1) +
   mean(predicted[actual == 0] == 0)) / 2
}


predictors <- train |> select(-obs_id, -y)

kable(data.frame(
  Rows = nrow(train),
  Predictors = ncol(predictors),
  Numerical = sum(sapply(predictors, is.numeric)),
  Categorical = sum(sapply(predictors, is.factor)),
  Missing = sum(is.na(train))
))

table(train$y)


skewness <- function(x) {
  mean((x - mean(x))^3) / mean((x - mean(x))^2)^(3/2)
}

numeric_summary <- predictors |>
  select(where(is.numeric)) |>
  pivot_longer(everything(), names_to = "predictor",
               values_to = "value") |>
  group_by(predictor) |>
  summarise(minimum = min(value), median = median(value),
            maximum = max(value), skewness = skewness(value),
            .groups = "drop") |>
  arrange(desc(abs(skewness)))

kable(numeric_summary, digits = 3,
      col.names = c("Predictor", "Minimum", "Median",
                    "Maximum", "Skewness"), longtable = TRUE)


train |>
  select(particles_per_ml, downtime_min_year) |>
  pivot_longer(everything(), names_to = "predictor",
               values_to = "value") |>
  mutate(Original = value, Log = log(value)) |>
  pivot_longer(c(Original, Log), names_to = "scale",
               values_to = "reading") |>
  mutate(scale = factor(scale, levels = c("Original", "Log")),
         predictor = recode(predictor,
           particles_per_ml = "Oil particles (per mL)",
           downtime_min_year = "Past-year downtime (minutes)")) |>
  ggplot(aes(x = reading)) +
  geom_histogram(bins = 30, fill = "steelblue", colour = "white") +
  facet_wrap(vars(predictor, scale), scales = "free", ncol = 2) +
  labs(x = "Predictor value", y = "Count") +
  theme_minimal()

sapply(train[c("particles_per_ml", "downtime_min_year")],
       function(x) skewness(log(x)))


category_summary <- predictors |>
  select(where(is.factor)) |>
  mutate(across(everything(), as.character)) |>
  pivot_longer(everything(), names_to = "predictor",
               values_to = "level") |>
  count(predictor, level) |>
  group_by(predictor) |>
  mutate(proportion = n / sum(n)) |>
  ungroup()

kable(category_summary, digits = 3)


prepare <- function(d) {
  stopifnot(
    all(d$particles_per_ml > 0),
    all(d$downtime_min_year > 0)
  )

  d |>
    # Reduce the strong right skew in particle concentration.
    mutate(particles_per_ml = log(particles_per_ml)) |>
    # Reduce the strong right skew in past-year downtime.
    mutate(downtime_min_year = log(downtime_min_year))
}

train_ready <- prepare(train) |> select(-obs_id)
test_ready <- prepare(test)


plain_fit <- glm(y ~ ., family = binomial,
                 data = select(train, -obs_id))

set.seed(seed)
fold_id <- integer(nrow(train))
for (class in c(0, 1)) {
  rows <- which(train$y == class)
  fold_id[rows] <- sample(rep(1:5, length.out = length(rows)))
}

cv_prob <- numeric(nrow(train))
for (k in 1:5) {
  cv_train <- train[fold_id != k, ]
  cv_test <- train[fold_id == k, ]
  cv_fit <- glm(y ~ ., family = binomial,
                data = select(cv_train, -obs_id))
  cv_prob[fold_id == k] <- predict(cv_fit, newdata = cv_test,
                                  type = "response")
}

plain_pred <- ifelse(cv_prob > 0.5, 1, 0)
kable(table(Actual = train$y, Predicted = plain_pred))


model_performance <- function(model, prob, cutoff) {
  predicted <- ifelse(prob > cutoff, 1, 0)
  data.frame(
    model = model, cutoff = cutoff,
    sensitivity = mean(predicted[train$y == 1] == 1),
    specificity = mean(predicted[train$y == 0] == 0),
    balanced_accuracy = balanced_accuracy(train$y, predicted)
  )
}

mean(plain_pred == train$y)
kable(model_performance("M0", cv_prob, 0.5), digits = 3)


cutoffs <- seq(0.01, 0.99, by = 0.01)

cutoff_scores <- function(actual, prob) {
  sapply(cutoffs, function(c) {
    balanced_accuracy(actual, ifelse(prob > c, 1, 0))
  })
}

scores <- cutoff_scores(train$y, cv_prob)
best_cutoff <- cutoffs[which.max(scores)]



fit_full <- function(d) {
  glm(y ~ ., family = binomial, data = d)
}

cv_predictions <- function(d, folds, fit_model) {
  prob <- numeric(nrow(d))

  for (k in sort(unique(folds))) {
    fit <- fit_model(d[folds != k, , drop = FALSE])

    prob[folds == k] <- predict(
      fit,
      newdata = d[folds == k, , drop = FALSE],
      type = "response"
    )
  }

  prob
}

fit_log <- fit_full(train_ready)

cv_prob_log <- cv_predictions(
  train_ready, fold_id, fit_full
)

scores_log <- cutoff_scores(train$y, cv_prob_log)
best_cutoff_log <- cutoffs[which.max(scores_log)]



# Treat each categorical predictor as one term.
# Keep it if at least one level is significant.

term_pvalues <- function(fit) {
  terms_used <- attr(terms(fit), "term.labels")
  mm <- model.matrix(fit)
  p <- coef(summary(fit))[, 4]

  result <- sapply(seq_along(terms_used), function(i) {
    cols <- colnames(mm)[attr(mm, "assign") == i]
    min(p[cols])
  })

  setNames(result, terms_used)
}

backward_elimination <- function(d) {
  fit <- fit_full(d)

  repeat {
    p <- term_pvalues(fit)

    if (length(p) == 0) break

    stopifnot(all(is.finite(p)))

    if (all(p < 0.05)) break

    remaining <- setdiff(names(p), names(which.max(p)))

    f <- if (length(remaining)) {
      reformulate(remaining, response = "y")
    } else {
      y ~ 1
    }

    fit <- glm(f, family = binomial, data = d)
  }

  fit
}

fit_reduced <- backward_elimination(train_ready)

cv_prob_reduced <- cv_predictions(
  train_ready, fold_id, backward_elimination
)

scores_reduced <- cutoff_scores(train$y, cv_prob_reduced)
best_cutoff_reduced <- cutoffs[which.max(scores_reduced)]

length(attr(terms(fit_reduced), "term.labels"))



vif_table <- function(fit) {
  v <- car::vif(fit)

  if (is.matrix(v)) {
    data.frame(
      predictor = rownames(v),
      adjusted_VIF = v[, "GVIF^(1/(2*Df))"]^2
    )
  } else {
    data.frame(
      predictor = names(v),
      adjusted_VIF = as.numeric(v)
    )
  }
}

vif_full <- vif_table(fit_log)
vif_reduced <- vif_table(fit_reduced)

kable(
  vif_reduced |>
    filter(adjusted_VIF > 5),
  digits = 2,
  row.names = FALSE
)


vif_full |>
  filter(adjusted_VIF > 5) |>
  ggplot(aes(x = adjusted_VIF,
             y = reorder(predictor, adjusted_VIF))) +
  geom_col(fill = "steelblue") +
  geom_vline(xintercept = 5, linetype = "dashed") +
  labs(x = "Adjusted VIF", y = NULL,
       title = "High VIFs in the full transformed model") +
  theme_minimal()


# Remove the term with the highest adjusted VIF,
# then recalculate VIFs before the next removal.

fit_vif <- function(d) {
  remaining <- setdiff(names(d), "y")

  repeat {
    if (length(remaining) <= 1) break

    fit <- glm(
      reformulate(remaining, response = "y"),
      family = binomial, data = d
    )

    v <- vif_table(fit)

    if (max(v$adjusted_VIF) <= 5) break

    remaining <- setdiff(
      remaining,
      v$predictor[which.max(v$adjusted_VIF)]
    )
  }

  backward_elimination(d |> select(y, all_of(remaining)))
}

fit_m4 <- fit_vif(train_ready)

cv_prob_m4 <- cv_predictions(
  train_ready, fold_id, fit_vif
)

scores_m4 <- cutoff_scores(train$y, cv_prob_m4)
best_cutoff_m4 <- cutoffs[which.max(scores_m4)]

length(attr(terms(fit_m4), "term.labels"))
max(vif_table(fit_m4)$adjusted_VIF)



make_folds <- function(y, k, random_seed) {
  set.seed(random_seed)
  folds <- integer(length(y))

  for (class in c(0, 1)) {
    rows <- which(y == class)

    folds[rows] <- sample(
      rep(seq_len(k), length.out = length(rows))
    )
  }

  folds
}

lasso_selection <- function(d) {
  tt <- terms(y ~ ., data = d)
  mm <- model.matrix(tt, data = d)

  x <- mm[, -1, drop = FALSE]
  term_index <- attr(mm, "assign")[-1]
  term_names <- attr(tt, "term.labels")

  inner_fold <- make_folds(d$y, 5, seed)

  lasso <- glmnet::cv.glmnet(
    x, d$y,
    family = "binomial",
    alpha = 1,
    foldid = inner_fold,
    type.measure = "deviance",
    standardize = TRUE
  )

  b <- as.matrix(coef(lasso, s = "lambda.min"))
  active <- which(b[-1, 1] != 0)
  selected <- unique(term_names[term_index[active]])

  list(selected = selected, lambda = lasso$lambda.min)
}

fit_lasso <- function(d) {
  selected <- lasso_selection(d)$selected

  backward_elimination(
    d |> select(y, all_of(selected))
  )
}

lasso_screen <- lasso_selection(train_ready)

length(lasso_screen$selected)
lasso_screen$lambda

fit_m5 <- fit_lasso(train_ready)

cv_prob_m5 <- cv_predictions(
  train_ready, fold_id, fit_lasso
)

scores_m5 <- cutoff_scores(train$y, cv_prob_m5)
best_cutoff_m5 <- cutoffs[which.max(scores_m5)]

length(attr(terms(fit_m5), "term.labels"))
max(vif_table(fit_m5)$adjusted_VIF)



comparison <- bind_rows(
  model_performance("M0", cv_prob, 0.5),
  model_performance("M1", cv_prob, best_cutoff),
  model_performance("M2", cv_prob_log, best_cutoff_log),
  model_performance("M3", cv_prob_reduced,
                    best_cutoff_reduced),
  model_performance("M4", cv_prob_m4,
                    best_cutoff_m4),
  model_performance("M5", cv_prob_m5,
                    best_cutoff_m5)
)

# Observed scores from the six AR3-Test submissions.
comparison$practice_BA <- c(
  0.588, 0.710, 0.787, 0.781, 0.777, 0.789
)

kable(
  comparison, digits = 3,
  col.names = c("Model", "Cutoff", "Sensitivity",
                "Specificity", "CV BA", "Practice BA")
)

candidate_fits <- list(
  M3 = fit_reduced,
  M4 = fit_m4,
  M5 = fit_m5
)

model_diagnostics <- data.frame(
  Model = names(candidate_fits),
  Predictors = sapply(candidate_fits, function(f) {
    length(attr(terms(f), "term.labels"))
  }),
  Max_VIF = sapply(candidate_fits, function(f) {
    max(vif_table(f)$adjusted_VIF)
  }),
  AIC = sapply(candidate_fits, AIC)
)

kable(model_diagnostics, digits = 3, row.names = FALSE)


tibble(
  cutoff = cutoffs,
  M1 = scores,
  M2 = scores_log,
  M3 = scores_reduced,
  M4 = scores_m4,
  M5 = scores_m5
) |>
  pivot_longer(-cutoff,
               names_to = "Model", values_to = "BA") |>
  ggplot(aes(x = cutoff, y = BA, colour = Model)) +
  geom_line() +
  labs(x = "Classification cutoff",
       y = "Cross-validated balanced accuracy") +
  theme_minimal()


outer_fold <- make_folds(train_ready$y, 5, seed + 1)

candidates <- list(
  M3 = backward_elimination,
  M4 = fit_vif,
  M5 = fit_lasso
)

# Select predictors and tune the cutoff within
# each outer training set, then evaluate on
# the held-out outer fold.

nested_cv <- function(d, fit_model) {
  pred <- integer(nrow(d))
  chosen_cutoffs <- numeric(5)

  for (k in 1:5) {
    outer_train <- d[outer_fold != k, , drop = FALSE]
    outer_test <- d[outer_fold == k, , drop = FALSE]

    inner_fold <- make_folds(
      outer_train$y, 5, seed + k + 1
    )

    inner_prob <- cv_predictions(
      outer_train, inner_fold, fit_model
    )

    inner_scores <- cutoff_scores(
      outer_train$y, inner_prob
    )

    chosen_cutoffs[k] <- cutoffs[which.max(inner_scores)]

    fit <- fit_model(outer_train)

    outer_prob <- predict(
      fit, newdata = outer_test, type = "response"
    )

    pred[outer_fold == k] <- ifelse(
      outer_prob > chosen_cutoffs[k], 1, 0
    )
  }

  list(pred = pred, cutoffs = chosen_cutoffs)
}

nested_results <- lapply(candidates, function(f) {
  nested_cv(train_ready, f)
})

nested_summary <- bind_rows(
  lapply(names(nested_results), function(m) {
    r <- nested_results[[m]]

    data.frame(
      Model = m,
      Sensitivity = mean(r$pred[train$y == 1] == 1),
      Specificity = mean(r$pred[train$y == 0] == 0),
      BA = balanced_accuracy(train$y, r$pred)
    )
  })
)

kable(nested_summary, digits = 3)

kable(
  do.call(rbind, lapply(nested_results, function(r) {
    r$cutoffs
  })),
  digits = 2,
  col.names = paste("Fold", 1:5)
)



final_fit <- fit_m4
cutoff <- best_cutoff_m4

cutoff
length(attr(terms(final_fit), "term.labels"))

coef_table <- as.data.frame(coef(summary(final_fit)))

coef_table[, 4] <- format.pval(
  coef_table[, 4], digits = 3, eps = 1e-16
)

kable(coef_table, digits = 5)

stopifnot(
  inherits(final_fit, "glm"),
  final_fit$family$family == "binomial",
  final_fit$converged,
  all(term_pvalues(final_fit) < 0.05)
)


final_cv_pred <- nested_results$M4$pred

kable(table(
  Actual = train$y,
  Predicted = final_cv_pred
))

kable(
  nested_summary |>
    filter(Model == "M4"),
  digits = 3
)


b <- coef(final_fit)

particle_q <- quantile(
  train$particles_per_ml, c(0.25, 0.75)
)

downtime_q <- quantile(
  train$downtime_min_year, c(0.25, 0.75)
)

particle_or <- exp(
  b["particles_per_ml"] *
    log(particle_q[2] / particle_q[1])
)

downtime_or <- exp(
  b["downtime_min_year"] *
    log(downtime_q[2] / downtime_q[1])
)

region_or <- exp(b["plant_regionWest"])

kable(data.frame(
  Predictor = c("Oil particles", "Plant region",
                "Previous downtime"),
  Comparison = c("25th to 75th percentile",
                 "West vs. East",
                 "25th to 75th percentile"),
  Odds_ratio = c(particle_or, region_or, downtime_or)
), digits = 2, row.names = FALSE)


# Predict the AR3-Final readings using the final model.
prob <- predict(final_fit, newdata = test_ready,
                type = "response")
pred <- ifelse(prob > cutoff, 1, 0)

submission <- data.frame(id = test$id, y = pred)

# Check that every test reading has one valid prediction.
stopifnot(
  identical(names(submission), c("id", "y")),
  nrow(submission) == 6000,
  nrow(submission) == nrow(test),
  identical(submission$id, test$id),
  !anyDuplicated(submission$id),
  !anyNA(submission),
  all(submission$y %in% c(0, 1))
)

kable(table(Predicted = submission$y))

dir.create("outputs", showWarnings = FALSE)
write.csv(submission, "outputs/submission.csv",
          row.names = FALSE)

