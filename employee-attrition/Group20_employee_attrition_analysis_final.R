# ================================================================
# CT127-3-2 Programming for Data Analysis - Group Assignment
# ================================================================
# Contributor A   - Work Conditions Analysis & Extra Features
# Contributor B    - Compensation and Career Growth Analysis & Extra Features
# Contributor C            - Workplace Experience Analysis & Extra Features
# ================================================================

# Main Hypothesis
#
# H0 Main: There is no significant relationship between employee-related
# factors and employee attrition.
#
# H1 Main: There is a significant relationship between employee-related
# factors and employee attrition.

rm(list = ls())
set.seed(123)

# =============================================================================
# SECTION 0: Environment Setup
# =============================================================================

install_if_missing <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, dependencies = TRUE, repos = "https://cloud.r-project.org")
  }
  suppressPackageStartupMessages(library(pkg, character.only = TRUE))
}

install_if_missing("ggplot2")
install_if_missing("rpart")
install_if_missing("rpart.plot")
install_if_missing("pROC")
install_if_missing("scales")
install_if_missing("grid")

if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  script_path <- rstudioapi::getSourceEditorContext()$path
  if (nzchar(script_path)) {
    setwd(dirname(script_path))
  }
}

project_dir <- getwd()
output_dir <- file.path(project_dir, "outputs")
figure_dir <- file.path(project_dir, "figures")

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)

cat("Project directory:", project_dir, "\n")
cat("Output directory :", output_dir, "\n")
cat("Figure directory :", figure_dir, "\n")

# =============================================================================
# SECTION 0.1: Helpers and Theme
# =============================================================================

PAL_MAIN <- c("No" = "#4E79A7", "Yes" = "#E15759")
PAL_OBJ1 <- c("No" = "#B5451B", "Yes" = "#F0A500")
PAL_OBJ2 <- c("No" = "#1B7A3E", "Yes" = "#17BECF")
PAL_OBJ3 <- c("No" = "#5C2D91", "Yes" = "#B07FCA")
PAL_EXTRA <- c("#E3F2FD", "#0D47A1")

theme_report <- function(base_size = 13) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 15, hjust = 0.5, colour = "#1f1f1f"),
      plot.subtitle = ggplot2::element_text(size = 11, hjust = 0.5, colour = "#4c4c4c"),
      axis.title = ggplot2::element_text(face = "bold", size = 11),
      axis.text = ggplot2::element_text(size = 10, colour = "#333333"),
      legend.title = ggplot2::element_text(face = "bold", size = 10),
      legend.text = ggplot2::element_text(size = 9.5),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "grey90", linewidth = 0.35),
      strip.text = ggplot2::element_text(face = "bold", size = 10),
      plot.margin = ggplot2::margin(12, 18, 12, 18)
    )
}

save_fig <- function(plot_obj, name, width = 10, height = 6.5) {
  ggplot2::ggsave(file.path(figure_dir, name), plot_obj, width = width, height = height, dpi = 400, bg = "white")
  invisible(plot_obj)
}

str_clean <- function(x) {
  tolower(trimws(as.character(x)))
}

mode_val <- function(x) {
  x <- x[!is.na(x)]
  tab <- table(x)
  names(tab)[which.max(tab)]
}

sig_label <- function(p) {
  if (is.na(p)) {
    "p = NA"
  } else if (p < 0.001) {
    "p < 0.001"
  } else if (p < 0.01) {
    "p < 0.01"
  } else if (p < 0.05) {
    "p < 0.05"
  } else {
    paste0("p = ", round(p, 3))
  }
}

decision_label <- function(p) {
  ifelse(!is.na(p) && p < 0.05, "Reject H0", "Fail to reject H0")
}

tidy_pct <- function(tbl, var_name = "Group") {
  df <- as.data.frame(tbl)
  names(df) <- c(var_name, "Attrition", "Count")
  df$RowPct <- ave(df$Count, df[[var_name]], FUN = function(x) round(x / sum(x) * 100, 1))
  df
}

yes_rate_by_group <- function(tbl) {
  pct <- prop.table(tbl, margin = 1) * 100
  if (!"Yes" %in% colnames(pct)) {
    return(setNames(rep(NA_real_, nrow(pct)), rownames(pct)))
  }
  pct[, "Yes"]
}

top_attrition_text <- function(tbl, suffix = "has the highest attrition rate") {
  rates <- yes_rate_by_group(tbl)
  top_group <- names(which.max(rates))[1]
  paste0(top_group, " ", suffix, " (", round(rates[top_group], 1), "%)")
}

median_comparison_text <- function(no_vals, yes_vals, higher_text, lower_text, similar_text) {
  no_med <- median(no_vals, na.rm = TRUE)
  yes_med <- median(yes_vals, na.rm = TRUE)
  if (isTRUE(all.equal(no_med, yes_med))) {
    similar_text
  } else if (yes_med > no_med) {
    higher_text
  } else {
    lower_text
  }
}

safe_chi <- function(tbl) {
  suppressWarnings(chisq.test(tbl, correct = FALSE))
}

safe_wilcox <- function(formula, data) {
  suppressWarnings(wilcox.test(formula, data = data, exact = FALSE))
}

sample_class_indices <- function(idx, prop = 0.7) {
  n <- length(idx)
  if (n == 0) return(integer(0))
  if (n == 1) return(idx)
  take <- min(n - 1, max(1, round(n * prop)))
  sample(idx, take)
}

metrics_from_cm <- function(actual, predicted, model_name) {
  cm <- table(Actual = actual, Predicted = predicted)
  tp <- if ("Yes" %in% rownames(cm) && "Yes" %in% colnames(cm)) cm["Yes", "Yes"] else 0
  tn <- if ("No" %in% rownames(cm) && "No" %in% colnames(cm)) cm["No", "No"] else 0
  fp <- if ("No" %in% rownames(cm) && "Yes" %in% colnames(cm)) cm["No", "Yes"] else 0
  fn <- if ("Yes" %in% rownames(cm) && "No" %in% colnames(cm)) cm["Yes", "No"] else 0
  acc <- (tp + tn) / sum(cm)
  spec <- if (tn + fp == 0) NA else tn / (tn + fp)
  pre <- if (tp + fp == 0) NA else tp / (tp + fp)
  rec <- if (tp + fn == 0) NA else tp / (tp + fn)
  f1 <- if (any(is.na(c(pre, rec))) || (pre + rec) == 0) NA else 2 * pre * rec / (pre + rec)
  bal_acc <- if (any(is.na(c(rec, spec)))) NA else (rec + spec) / 2

  list(
    cm = cm,
    df = data.frame(
      Model = model_name,
      Accuracy = round(acc, 4),
      Balanced_Accuracy = round(bal_acc, 4),
      Precision = round(pre, 4),
      Recall = round(rec, 4),
      Specificity = round(spec, 4),
      F1_Score = round(f1, 4)
    )
  )
}

make_stratified_folds <- function(y, k = 5, seed = 123) {
  set.seed(seed)
  y <- as.character(y)
  folds <- vector("list", k)
  yes_ids <- sample(which(y == "Yes"))
  no_ids <- sample(which(y == "No"))

  for (i in seq_along(yes_ids)) {
    folds[[(i - 1) %% k + 1]] <- c(folds[[(i - 1) %% k + 1]], yes_ids[i])
  }
  for (i in seq_along(no_ids)) {
    folds[[(i - 1) %% k + 1]] <- c(folds[[(i - 1) %% k + 1]], no_ids[i])
  }
  folds
}

tune_threshold <- function(actual, probs, thresholds = seq(0.25, 0.65, by = 0.05)) {
  scores <- data.frame(Threshold = thresholds, F1 = NA_real_, Recall = NA_real_, Precision = NA_real_)

  for (i in seq_along(thresholds)) {
    pred <- factor(ifelse(probs >= thresholds[i], "Yes", "No"), levels = c("No", "Yes"))
    met <- metrics_from_cm(actual, pred, "tmp")$df
    scores$F1[i] <- met$F1_Score
    scores$Recall[i] <- met$Recall
    scores$Precision[i] <- met$Precision
  }

  best_i <- order(-scores$F1, -scores$Recall, scores$Threshold)[1]
  list(best_threshold = scores$Threshold[best_i], summary = scores)
}

fit_weighted_logistic <- function(df, weights) {
  model_df <- df
  model_df$AttritionFlag <- as.integer(model_df$Attrition == "Yes")
  stats::glm(AttritionFlag ~ . - Attrition, data = model_df, family = quasibinomial(), weights = weights)
}

fit_imputation <- function(df) {
  numeric_cols <- names(df)[sapply(df, is.numeric)]
  factor_cols <- setdiff(names(df), numeric_cols)

  list(
    numeric = lapply(df[numeric_cols], function(x) median(x, na.rm = TRUE)),
    factor = lapply(df[factor_cols], function(x) mode_val(x[!is.na(x)]))
  )
}

apply_imputation <- function(df, rules) {
  for (col in names(rules$numeric)) {
    if (!col %in% names(df)) next
    df[[col]][is.na(df[[col]])] <- rules$numeric[[col]]
  }
  for (col in names(rules$factor)) {
    if (!col %in% names(df)) next
    df[[col]][is.na(df[[col]])] <- rules$factor[[col]]
  }
  df
}

cv_compare_models <- function(df, cat_cols, k = 5, seed = 123) {
  folds <- make_stratified_folds(df$Attrition, k = k, seed = seed)
  cv_rows <- list()
  threshold_rows <- list()
  thresholds <- seq(0.25, 0.65, by = 0.05)

  for (fold_id in seq_len(k)) {
    valid_ids <- folds[[fold_id]]
    fold_train <- df[-valid_ids, , drop = FALSE]
    fold_valid <- df[valid_ids, , drop = FALSE]

    for (col in cat_cols) {
      if (!col %in% names(fold_train)) next
      fold_train[[col]] <- factor(fold_train[[col]])
      fold_valid[[col]] <- factor(fold_valid[[col]], levels = levels(fold_train[[col]]))
    }

    fold_rules <- fit_imputation(fold_train)
    fold_train <- apply_imputation(fold_train, fold_rules)
    fold_valid <- apply_imputation(fold_valid, fold_rules)

    fold_const <- sapply(fold_train, function(x) length(unique(na.omit(x))) < 2)
    if (any(fold_const)) {
      fold_train <- fold_train[, !fold_const, drop = FALSE]
      fold_valid <- fold_valid[, !fold_const, drop = FALSE]
    }

    pos_weight <- sum(fold_train$Attrition == "No") / sum(fold_train$Attrition == "Yes")
    obs_weights <- ifelse(fold_train$Attrition == "Yes", pos_weight, 1)

    fold_log <- fit_weighted_logistic(fold_train, obs_weights)
    fold_log_prob <- predict(fold_log, newdata = fold_valid, type = "response")
    actual_valid <- factor(fold_valid$Attrition, levels = c("No", "Yes"))

    tuned <- tune_threshold(actual_valid, fold_log_prob, thresholds = thresholds)
    threshold_rows[[length(threshold_rows) + 1]] <- data.frame(
      Fold = fold_id,
      Model = "Weighted Logistic Regression",
      Threshold = tuned$best_threshold
    )

    log_pred <- factor(ifelse(fold_log_prob >= tuned$best_threshold, "Yes", "No"), levels = c("No", "Yes"))
    log_met <- metrics_from_cm(actual_valid, log_pred, "Weighted Logistic Regression")$df
    log_met$AUC <- round(pROC::auc(pROC::roc(as.integer(actual_valid == "Yes"), fold_log_prob, quiet = TRUE)), 4)
    log_met$Fold <- fold_id
    cv_rows[[length(cv_rows) + 1]] <- log_met

    fold_tree <- rpart::rpart(
      Attrition ~ ., data = fold_train, method = "class",
      parms = list(prior = prop.table(table(fold_train$Attrition))),
      control = rpart::rpart.control(cp = 0.01, minsplit = 20)
    )
    fold_tree_prob <- predict(fold_tree, newdata = fold_valid, type = "prob")[, "Yes"]
    tuned_tree <- tune_threshold(actual_valid, fold_tree_prob, thresholds = thresholds)
    threshold_rows[[length(threshold_rows) + 1]] <- data.frame(
      Fold = fold_id,
      Model = "Decision Tree",
      Threshold = tuned_tree$best_threshold
    )
    tree_pred <- factor(ifelse(fold_tree_prob >= tuned_tree$best_threshold, "Yes", "No"), levels = c("No", "Yes"))
    tree_met <- metrics_from_cm(actual_valid, tree_pred, "Decision Tree")$df
    tree_met$AUC <- round(pROC::auc(pROC::roc(as.integer(actual_valid == "Yes"), fold_tree_prob, quiet = TRUE)), 4)
    tree_met$Fold <- fold_id
    cv_rows[[length(cv_rows) + 1]] <- tree_met
  }

  list(
    fold_metrics = do.call(rbind, cv_rows),
    thresholds = do.call(rbind, threshold_rows)
  )
}

write_lines_safe <- function(lines, filename) {
  writeLines(lines, file.path(output_dir, filename))
}

# =============================================================================
# SECTION 1: Data Import
# =============================================================================

cat("\n===== SECTION 1: Data Import =====\n")

possible_paths <- c(
  file.path(project_dir, "4. dataset_employee_attrition.csv"),
  file.path(project_dir, "4. dataset_employee_attrition (1).csv"),
  file.path(project_dir, "4. dataset_employee_attrition (2).csv"),
  file.path(project_dir, "dataset_employee_attrition.csv"),
  file.path(project_dir, "employee_attrition.csv"),
  "./data/4. dataset_employee_attrition.csv",
  "./data/4. dataset_employee_attrition (1).csv",
  "./data/4. dataset_employee_attrition (2).csv"
)

data_path <- possible_paths[file.exists(possible_paths)][1]
if (is.na(data_path)) {
  stop("CSV file not found. Place the dataset in the project folder or Downloads.")
}

employee_raw <- read.csv(
  data_path,
  stringsAsFactors = FALSE,
  na.strings = c("", "NA", "N/A", "Nil", "nil", "NULL")
)

cat("File     :", data_path, "\n")
cat("Rows     :", nrow(employee_raw), "\n")
cat("Columns  :", ncol(employee_raw), "\n")

# =============================================================================
# SECTION 2: Data Cleaning
# =============================================================================

cat("\n===== SECTION 2: Data Cleaning =====\n")

ec <- employee_raw
names(ec) <- gsub("\\.", "", gsub(" ", "", tools::toTitleCase(tolower(names(ec)))))

ar <- str_clean(ec$Attrition)
ec$Attrition <- ifelse(ar %in% c("yes", "y", "1"), "Yes",
                       ifelse(ar %in% c("no", "n", "0"), "No", NA))

num_cols <- intersect(
  c(
    "Age", "Dailyrate", "Distancefromhome", "Education", "Employeecount",
    "Employeenumber", "Environmentsatisfaction", "Hourlyrate", "Jobinvolvement",
    "Joblevel", "Jobsatisfaction", "Monthlyincome", "Monthlyrate",
    "Numcompaniesworked", "Percentsalaryhike", "Performancerating",
    "Relationshipsatisfaction", "Standardhours", "Stockoptionlevel",
    "Totalworkingyears", "Trainingtimeslastyear", "Worklifebalance",
    "Yearsatcompany", "Yearsincurrentrole", "Yearssincelastpromotion",
    "Yearswithcurrmanager"
  ),
  names(ec)
)

ec[num_cols] <- lapply(ec[num_cols], function(x) {
  x <- gsub("[^0-9\\.]", "", as.character(x))
  x[x == ""] <- NA
  as.numeric(x)
})

likert_cols <- intersect(
  c(
    "Environmentsatisfaction", "Jobsatisfaction", "Jobinvolvement",
    "Worklifebalance", "Relationshipsatisfaction", "Performancerating"
  ),
  names(ec)
)

for (col in likert_cols) {
  bad <- !is.na(ec[[col]]) & (ec[[col]] < 1 | ec[[col]] > 4)
  if (any(bad)) ec[[col]][bad] <- NA
}

ot <- str_clean(ec$Overtime)
ec$Overtime <- ifelse(ot %in% c("yes", "y", "2"), "Yes",
                      ifelse(ot %in% c("no", "n", "0", "1"), "No", NA))

gr <- str_clean(ec$Gender)
ec$Gender <- ifelse(gr %in% c("female", "f", "1"), "Female",
                    ifelse(gr %in% c("male", "m", "2"), "Male", NA))

dr <- gsub("\\s+", " ", gsub("_", " ", str_clean(ec$Department)))
ec$Department <- ifelse(dr %in% c("human resources", "hr", "1"), "Human Resources",
                        ifelse(dr %in% c("research & development", "research and development", "r&d", "rnd", "r and d", "2"), "Research & Development",
                               ifelse(dr %in% c("sales", "sale", "3"), "Sales", NA)))

bt <- gsub("\\s+", " ", gsub("[-_]", " ", str_clean(ec$Businesstravel)))
ec$Businesstravel <- ifelse(bt %in% c("non travel", "no travel", "nontravel", "nil", "1"), "Non-Travel",
                            ifelse(bt %in% c("travel frequently", "frequently", "frequent", "2"), "Travel Frequently",
                                   ifelse(bt %in% c("travel rarely", "rarely", "rare", "3"), "Travel Rarely", NA)))

ms <- str_clean(ec$Maritalstatus)
ec$Maritalstatus <- ifelse(ms %in% c("divorced", "1"), "Divorced",
                           ifelse(ms %in% c("married", "2"), "Married",
                                  ifelse(ms %in% c("single", "3"), "Single", NA)))

ef <- gsub("_", " ", str_clean(ec$Educationfield))
ec$Educationfield <- ifelse(ef %in% c("human resources", "hr", "1"), "Human Resources",
                            ifelse(ef %in% c("life sciences", "life science", "ls", "2"), "Life Sciences",
                                   ifelse(ef %in% c("marketing", "mkt", "3"), "Marketing",
                                          ifelse(ef %in% c("medical", "medical sciences", "med", "4"), "Medical",
                                                 ifelse(ef %in% c("other", "others", "5"), "Other",
                                                        ifelse(ef %in% c("technical degree", "technical", "td", "6"), "Technical Degree", NA))))))

jr <- gsub("\\s+", " ", str_clean(ec$Jobrole))
ec$Jobrole <- ifelse(jr %in% c("healthcare representative", "healthcare rep"), "Healthcare Representative",
                     ifelse(jr %in% c("human resources", "hr", "hr rep", "human resources representative"), "Human Resources",
                            ifelse(jr %in% c("lab technician", "laboratory technician"), "Laboratory Technician",
                                   ifelse(jr %in% c("manager"), "Manager",
                                          ifelse(jr %in% c("manufacturing director", "manufacture director"), "Manufacturing Director",
                                                 ifelse(jr %in% c("research director"), "Research Director",
                                                        ifelse(jr %in% c("research scientist"), "Research Scientist",
                                                               ifelse(jr %in% c("sales executive", "sales exe"), "Sales Executive",
                                                                      ifelse(jr %in% c("sales representative", "sales rep"), "Sales Representative", NA)))))))))

n_before <- nrow(ec)
ec <- ec[!is.na(ec$Attrition), ]
cat("Removed rows with missing Attrition:", n_before - nrow(ec), "\n")

dup_mask <- duplicated(ec)
cat("Removed duplicates:", sum(dup_mask), "\n")
ec <- ec[!dup_mask, ]

drop_cols <- intersect(c("Employeenumber", "Employeecount", "Over18", "Standardhours"), names(ec))
ec <- ec[, !names(ec) %in% drop_cols]
cat("Dropped columns:", paste(drop_cols, collapse = ", "), "\n")

cat_cols <- intersect(
  c("Attrition", "Businesstravel", "Department", "Educationfield", "Gender", "Jobrole", "Maritalstatus", "Overtime"),
  names(ec)
)

ec[cat_cols] <- lapply(ec[cat_cols], as.factor)
ec$Attrition <- factor(ec$Attrition, levels = c("No", "Yes"))

ec_analysis <- ec
ec_model <- ec

write.csv(ec_analysis, file.path(output_dir, "employee_attrition_cleaned_no_imputation.csv"), row.names = FALSE)

# =============================================================================
# SECTION 3: Validation
# =============================================================================

cat("\n===== SECTION 3: Validation =====\n")

att_cnt_raw <- table(ec_analysis$Attrition)
att_rate_raw <- round(prop.table(att_cnt_raw) * 100, 2)

val_tbl <- data.frame(
  Check = c("Rows", "Columns", "Missing values", "Duplicates", "Attrition No (n)",
            "Attrition Yes (n)", "Attrition No (%)", "Attrition Yes (%)", "Age range", "MonthlyIncome range"),
  Result = c(
    nrow(ec_analysis), ncol(ec_analysis), sum(is.na(ec_analysis)), sum(duplicated(ec_analysis)),
    att_cnt_raw["No"], att_cnt_raw["Yes"], att_rate_raw["No"], att_rate_raw["Yes"],
    paste(range(ec_analysis$Age, na.rm = TRUE), collapse = " - "),
    paste(range(ec_analysis$Monthlyincome, na.rm = TRUE), collapse = " - ")
  )
)

print(val_tbl)
write.csv(val_tbl, file.path(output_dir, "01_validation_summary.csv"), row.names = FALSE)

cat("Category checks after cleaning:\n")
print(table(ec_analysis$Department, useNA = "ifany"))
print(table(ec_analysis$Businesstravel, useNA = "ifany"))
print(table(ec_analysis$Jobrole, useNA = "ifany"))

# =============================================================================
# SECTION 4: Exploratory Data Analysis
# =============================================================================

cat("\n===== SECTION 4: EDA =====\n")

att_df <- data.frame(
  Attrition = names(att_cnt_raw),
  Count = as.integer(att_cnt_raw),
  Percentage = as.numeric(att_rate_raw)
)

p_eda_att <- ggplot2::ggplot(att_df, ggplot2::aes(x = Attrition, y = Count, fill = Attrition)) +
  ggplot2::geom_col(width = 0.55, colour = "white") +
  ggplot2::geom_text(ggplot2::aes(label = paste0(Count, "\n(", Percentage, "%)")), vjust = -0.35, fontface = "bold", size = 4.4) +
  ggplot2::scale_fill_manual(values = PAL_MAIN, guide = "none") +
  ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.16)), labels = scales::comma) +
  ggplot2::labs(
    title = "Employee Attrition - Overall Distribution",
    subtitle = paste0("Total employees: ", nrow(ec_analysis), " | Attrition rate: ", att_rate_raw["Yes"], "%"),
    x = "Attrition Status",
    y = "Number of Employees"
  ) +
  theme_report()

print(p_eda_att)
save_fig(p_eda_att, "eda_01_attrition_overview.png", 8, 6)

p_eda_age <- ggplot2::ggplot(ec_analysis, ggplot2::aes(x = Age, fill = Attrition, colour = Attrition)) +
  ggplot2::geom_density(alpha = 0.35, linewidth = 0.9, na.rm = TRUE) +
  ggplot2::scale_fill_manual(values = PAL_MAIN) +
  ggplot2::scale_colour_manual(values = PAL_MAIN) +
  ggplot2::labs(
    title = "Age Distribution by Attrition Status",
    subtitle = median_comparison_text(
      ec_analysis$Age[ec_analysis$Attrition == "No"],
      ec_analysis$Age[ec_analysis$Attrition == "Yes"],
      "Employees who left are older on average",
      "Employees who left are younger on average",
      "The age profiles are broadly similar across attrition groups"
    ),
    x = "Age",
    y = "Density",
    fill = "Attrition",
    colour = "Attrition"
  ) +
  theme_report()

print(p_eda_age)
save_fig(p_eda_age, "eda_02_age_density.png", 10, 6)

desc_vars <- intersect(
  c("Age", "Monthlyincome", "Joblevel", "Yearsatcompany", "Totalworkingyears", "Distancefromhome",
    "Jobsatisfaction", "Environmentsatisfaction", "Worklifebalance", "Relationshipsatisfaction"),
  names(ec_analysis)
)

desc_tbl <- do.call(rbind, lapply(desc_vars, function(v) {
  x <- ec_analysis[[v]]
  data.frame(
    Variable = v,
    N = sum(!is.na(x)),
    Min = round(min(x, na.rm = TRUE), 2),
    Q1 = round(quantile(x, 0.25, na.rm = TRUE), 2),
    Median = round(median(x, na.rm = TRUE), 2),
    Mean = round(mean(x, na.rm = TRUE), 2),
    Q3 = round(quantile(x, 0.75, na.rm = TRUE), 2),
    Max = round(max(x, na.rm = TRUE), 2),
    SD = round(sd(x, na.rm = TRUE), 2)
  )
}))
rownames(desc_tbl) <- NULL
write.csv(desc_tbl, file.path(output_dir, "eda_descriptive_statistics.csv"), row.names = FALSE)

# ============================================================
# ANALYSIS SECTIONS START HERE
# ============================================================

# =============================================================================
# SECTION 5: Hypotheses for Objective 1
# =============================================================================

# ============================================================
# Contributor A
# Objective 1: To examine whether work conditions are associated with employee attrition
#
# Analysis 1-1: Does OverTime affect employee attrition?
# Analysis 1-2: Does BusinessTravel affect employee attrition?
# Analysis 1-3: Does Department affect employee attrition?
# Analysis 1-4: Does DistanceFromHome differ between employees who left and stayed?
# EXTRA FEATURE 1: Correlation Ranking
# EXTRA FEATURE 2: Attrition Rate by Job Role
# ============================================================

cat("\n===== SECTION 5: Hypotheses for Objective 1 =====\n")

obj1_hyp <- c(
  "Objective 1: Examine whether work conditions are associated with employee attrition.",
  "1. OverTime vs Attrition",
  "   H0: There is no significant association between OverTime and Attrition.",
  "   H1: There is a significant association between OverTime and Attrition.",
  "2. Business Travel vs Attrition",
  "   H0: There is no significant association between Business Travel and Attrition.",
  "   H1: There is a significant association between Business Travel and Attrition.",
  "3. Department vs Attrition",
  "   H0: There is no significant association between Department and Attrition.",
  "   H1: There is a significant association between Department and Attrition.",
  "4. Distance From Home vs Attrition",
  "   H0: There is no significant difference in Distance From Home between employees who left and employees who stayed.",
  "   H1: There is a significant difference in Distance From Home between employees who left and employees who stayed."
)
cat(paste(obj1_hyp, collapse = "\n"), "\n")
write_lines_safe(obj1_hyp, "02_obj1_hypotheses.txt")

# =============================================================================
# SECTION 6: Objective 1 Analysis
# =============================================================================

cat("\n===== SECTION 6: Objective 1 - Work Conditions =====\n")

# Hypotheses for Analysis 1-1
# H0: There is no significant association between OverTime and Attrition.
# H1: There is a significant association between OverTime and Attrition.
# Analysis 1-1: Does OverTime affect employee attrition?

ot_tbl <- table(ec_analysis$Overtime, ec_analysis$Attrition)
ot_pct <- prop.table(ot_tbl, margin = 1) * 100
ot_chi <- safe_chi(ot_tbl)
ot_m <- as.matrix(ot_tbl)
or_ot <- if (all(c("No", "Yes") %in% rownames(ot_m)) && all(c("No", "Yes") %in% colnames(ot_m))) {
  round((ot_m["Yes", "Yes"] / ot_m["Yes", "No"]) / (ot_m["No", "Yes"] / ot_m["No", "No"]), 2)
} else {
  NA
}

ot_lol <- data.frame(
  Group = c("No Overtime", "Overtime"),
  Rate = c(ot_pct["No", "Yes"], ot_pct["Yes", "Yes"])
)

p_ot <- ggplot2::ggplot(ot_lol, ggplot2::aes(x = reorder(Group, Rate), y = Rate)) +
  ggplot2::geom_segment(ggplot2::aes(xend = reorder(Group, Rate), yend = 0), colour = PAL_OBJ1["Yes"], linewidth = 1.8) +
  ggplot2::geom_point(colour = PAL_OBJ1["No"], size = 10) +
  ggplot2::geom_text(ggplot2::aes(label = paste0(round(Rate, 1), "%")), fontface = "bold", size = 4.1, colour = "white") +
  ggplot2::coord_flip() +
  ggplot2::scale_y_continuous(limits = c(0, max(ot_lol$Rate) * 1.4), labels = function(x) paste0(x, "%")) +
  ggplot2::labs(
    title = "Obj 1 - Analysis 1: Attrition Rate by Overtime Status",
    subtitle = paste0(sig_label(ot_chi$p.value), " | ", decision_label(ot_chi$p.value), " | Odds Ratio = ", or_ot),
    x = NULL,
    y = "Attrition Rate (%)"
  ) +
  theme_report()

print(p_ot)
save_fig(p_ot, "obj1_1_overtime_lollipop.png", 9, 5.5)

# Hypotheses for Analysis 1-2
# H0: There is no significant association between BusinessTravel and Attrition.
# H1: There is a significant association between BusinessTravel and Attrition.
# Analysis 1-2: Does BusinessTravel affect employee attrition?

bt_tbl <- table(ec_analysis$Businesstravel, ec_analysis$Attrition)
bt_chi <- safe_chi(bt_tbl)
bt_df <- tidy_pct(bt_tbl, "BusinessTravel")
bt_df$BusinessTravel <- factor(bt_df$BusinessTravel, levels = c("Non-Travel", "Travel Rarely", "Travel Frequently"))

p_bt <- ggplot2::ggplot(bt_df, ggplot2::aes(x = BusinessTravel, y = RowPct, fill = Attrition)) +
  ggplot2::geom_col(position = "stack", width = 0.58, colour = "white", linewidth = 0.4) +
  ggplot2::geom_text(ggplot2::aes(label = ifelse(RowPct > 4, paste0(RowPct, "%"), "")), position = ggplot2::position_stack(vjust = 0.5), size = 4, fontface = "bold", colour = "white") +
  ggplot2::scale_fill_manual(values = PAL_OBJ1) +
  ggplot2::scale_y_continuous(labels = function(x) paste0(x, "%")) +
  ggplot2::labs(
    title = "Obj 1 - Analysis 2: Attrition by Business Travel Frequency",
    subtitle = paste0(sig_label(bt_chi$p.value), " | ", decision_label(bt_chi$p.value), "\n", top_attrition_text(bt_tbl)),
    x = "Business Travel Category",
    y = "Percentage of Employees (%)",
    fill = "Attrition"
  ) +
  theme_report()

print(p_bt)
save_fig(p_bt, "obj1_2_travel_stacked.png", 10, 6.5)

# Hypotheses for Analysis 1-3
# H0: There is no significant association between Department and Attrition.
# H1: There is a significant association between Department and Attrition.
# Analysis 1-3: Does Department affect employee attrition?

dept_tbl <- table(ec_analysis$Department, ec_analysis$Attrition)
dept_chi <- safe_chi(dept_tbl)
dept_df <- tidy_pct(dept_tbl, "Department")

p_dept <- ggplot2::ggplot(dept_df, ggplot2::aes(y = reorder(Department, RowPct), x = RowPct, fill = Attrition)) +
  ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.75), width = 0.65, colour = "white", linewidth = 0.3) +
  ggplot2::geom_text(ggplot2::aes(label = paste0(RowPct, "%")), position = ggplot2::position_dodge(width = 0.75), hjust = -0.15, size = 3.8) +
  ggplot2::scale_fill_manual(values = PAL_OBJ1) +
  ggplot2::scale_x_continuous(limits = c(0, 105), labels = function(x) paste0(x, "%")) +
  ggplot2::labs(
    title = "Obj 1 - Analysis 3: Attrition Rate by Department",
    subtitle = paste0(sig_label(dept_chi$p.value), " | ", decision_label(dept_chi$p.value), "\n", top_attrition_text(dept_tbl)),
    y = NULL,
    x = "Percentage of Employees (%)",
    fill = "Attrition"
  ) +
  theme_report()

print(p_dept)
save_fig(p_dept, "obj1_3_department_grouped.png", 11, 6)

# Hypotheses for Analysis 1-4
# H0: There is no significant difference in DistanceFromHome between employees who left and employees who stayed.
# H1: There is a significant difference in DistanceFromHome between employees who left and employees who stayed.
# Analysis 1-4: Does DistanceFromHome differ between employees who left and stayed?

dist_wx <- safe_wilcox(Distancefromhome ~ Attrition, data = ec_analysis)

p_dist <- ggplot2::ggplot(ec_analysis, ggplot2::aes(x = Attrition, y = Distancefromhome, fill = Attrition, colour = Attrition)) +
  ggplot2::geom_jitter(width = 0.22, alpha = 0.18, size = 1.1, shape = 16, na.rm = TRUE) +
  ggplot2::geom_boxplot(width = 0.42, alpha = 0.78, outlier.shape = NA, colour = "grey25", na.rm = TRUE) +
  ggplot2::scale_fill_manual(values = PAL_OBJ1, guide = "none") +
  ggplot2::scale_colour_manual(values = PAL_OBJ1, guide = "none") +
  ggplot2::labs(
    title = "Obj 1 - Analysis 4: Distance From Home by Attrition",
    subtitle = paste0(sig_label(dist_wx$p.value), " | ", decision_label(dist_wx$p.value), "\n",
                      median_comparison_text(
                        ec_analysis$Distancefromhome[ec_analysis$Attrition == "No"],
                        ec_analysis$Distancefromhome[ec_analysis$Attrition == "Yes"],
                        "Employees who left lived further from the workplace",
                        "Employees who left lived closer to the workplace",
                        "Distance from home is similar across attrition groups"
                      )),
    x = "Attrition Status",
    y = "Distance From Home"
  ) +
  theme_report()

print(p_dist)
save_fig(p_dist, "obj1_4_distance_boxplot.png", 9, 6.5)

obj1_sum <- data.frame(
  Objective = "Objective 1 - Work Conditions",
  Analysis = c("OverTime", "Business Travel", "Department", "Distance From Home"),
  Test = c("Chi-square", "Chi-square", "Chi-square", "Wilcoxon"),
  Why_Test = c(
    "Both variables are categorical.",
    "Both variables are categorical.",
    "Both variables are categorical.",
    "Distance is numeric and normality was not assumed."
  ),
  P_Value = round(c(ot_chi$p.value, bt_chi$p.value, dept_chi$p.value, dist_wx$p.value), 6),
  Decision = c(decision_label(ot_chi$p.value), decision_label(bt_chi$p.value), decision_label(dept_chi$p.value), decision_label(dist_wx$p.value)),
  Key_Finding = c(
    paste0("Odds Ratio = ", or_ot, "; ", ifelse(ot_pct["Yes", "Yes"] > ot_pct["No", "Yes"], "overtime employees show higher attrition", "non-overtime employees show higher attrition")),
    top_attrition_text(bt_tbl, "shows the highest attrition proportion"),
    top_attrition_text(dept_tbl),
    median_comparison_text(
      ec_analysis$Distancefromhome[ec_analysis$Attrition == "No"],
      ec_analysis$Distancefromhome[ec_analysis$Attrition == "Yes"],
      "Employees who left had a higher median distance from home",
      "Employees who left had a lower median distance from home",
      "Median distance from home was similar across attrition groups"
    )
  )
)
write.csv(obj1_sum, file.path(output_dir, "obj1_summary.csv"), row.names = FALSE)

# =============================================================================
# SECTION 6.1: Objective 1 Extra Features
# =============================================================================

# SECTION 12: Extra Feature 1 - Correlation Ranking

cat("\n===== SECTION 12: Extra Feature 1 - Correlation Ranking =====\n")

# EXTRA FEATURE 1 under Objective 1: Correlation Ranking

ec_extra <- ec_analysis
ec_extra$AttFlag <- as.integer(ec_extra$Attrition == "Yes")
num_df <- ec_extra[, sapply(ec_extra, is.numeric)]
att_cor <- cor(num_df, use = "complete.obs")[, "AttFlag"]
att_cor <- sort(att_cor[names(att_cor) != "AttFlag"])

readable <- c(
  Age = "Age",
  Dailyrate = "Daily Rate",
  Distancefromhome = "Distance From Home",
  Education = "Education",
  Environmentsatisfaction = "Environment Satisfaction",
  Hourlyrate = "Hourly Rate",
  Jobinvolvement = "Job Involvement",
  Joblevel = "Job Level",
  Jobsatisfaction = "Job Satisfaction",
  Monthlyincome = "Monthly Income",
  Monthlyrate = "Monthly Rate",
  Numcompaniesworked = "No. Companies Worked",
  Percentsalaryhike = "Salary Hike %",
  Performancerating = "Performance Rating",
  Relationshipsatisfaction = "Relationship Satisfaction",
  Stockoptionlevel = "Stock Option Level",
  Totalworkingyears = "Total Working Years",
  Trainingtimeslastyear = "Training Sessions (Last Year)",
  Worklifebalance = "Work-Life Balance",
  Yearsatcompany = "Years at Company",
  Yearsincurrentrole = "Years in Current Role",
  Yearssincelastpromotion = "Years Since Last Promotion",
  Yearswithcurrmanager = "Years With Current Manager"
)

cor_df <- data.frame(Variable = names(att_cor), Correlation = as.numeric(att_cor))
cor_df$Label <- ifelse(cor_df$Variable %in% names(readable), readable[cor_df$Variable], cor_df$Variable)
write.csv(cor_df, file.path(output_dir, "extra1_correlation_ranking.csv"), row.names = FALSE)

p_cor <- ggplot2::ggplot(cor_df, ggplot2::aes(x = reorder(Label, Correlation), y = Correlation, fill = Correlation > 0)) +
  ggplot2::geom_col(width = 0.72, colour = NA) +
  ggplot2::coord_flip() +
  ggplot2::scale_fill_manual(values = c("TRUE" = "#C0392B", "FALSE" = "#2980B9"), name = "Direction") +
  ggplot2::geom_hline(yintercept = 0, linewidth = 0.55, colour = "grey40") +
  ggplot2::labs(
    title = "Extra Feature 1: Numeric Variables Correlated with Attrition",
    subtitle = "Red = positive correlation | Blue = negative correlation",
    x = NULL,
    y = "Pearson Correlation with Attrition"
  ) +
  theme_report() +
  ggplot2::theme(legend.position = "bottom")

print(p_cor)
save_fig(p_cor, "extra1_correlation_diverging.png", 14, 10)

# SECTION 13: Extra Feature 2 - Attrition by Job Role

cat("\n===== SECTION 13: Extra Feature 2 - Attrition by Job Role =====\n")

# EXTRA FEATURE 2 under Objective 1: Attrition Rate by Job Role

role_tbl <- table(ec_analysis$Jobrole, ec_analysis$Attrition)
role_df <- tidy_pct(role_tbl, "JobRole")
role_yes <- role_df[role_df$Attrition == "Yes", ]
role_yes$JobRole <- reorder(role_yes$JobRole, role_yes$RowPct)
write.csv(role_yes, file.path(output_dir, "extra2_jobrole_attrition.csv"), row.names = FALSE)

p_role <- ggplot2::ggplot(role_yes, ggplot2::aes(x = JobRole, y = RowPct)) +
  ggplot2::geom_segment(ggplot2::aes(xend = JobRole, yend = 0), colour = "#7B2D8B", linewidth = 1.6) +
  ggplot2::geom_point(colour = "#C896D4", size = 9) +
  ggplot2::geom_text(ggplot2::aes(label = paste0(RowPct, "%")), size = 3.6, fontface = "bold", colour = "white") +
  ggplot2::coord_flip() +
  ggplot2::scale_y_continuous(limits = c(0, max(role_yes$RowPct) * 1.35), labels = function(x) paste0(x, "%")) +
  ggplot2::labs(
    title = "Extra Feature 2: Attrition Rate by Job Role",
    subtitle = "Highlights employee roles that may need targeted retention support",
    x = NULL,
    y = "Attrition Rate (%)"
  ) +
  theme_report()

print(p_role)
save_fig(p_role, "extra2_jobrole_lollipop.png", 12, 7.5)

# =============================================================================
# SECTION 7: Hypotheses for Objective 2
# =============================================================================

# ============================================================
# Contributor B
# Objective 2: To examine whether compensation and career growth factors are associated with attrition
#
# Analysis 2-1: Does MonthlyIncome differ between employees who left and stayed?
# Analysis 2-2: Does JobLevel differ between employees who left and stayed?
# Analysis 2-3: Does YearsAtCompany differ between employees who left and stayed?
# Analysis 2-4: Does YearsSinceLastPromotion differ between employees who left and stayed?
# EXTRA FEATURE 7: Decision Tree Variable Importance
# EXTRA FEATURE 8: Department and Overtime Risk Matrix
# ============================================================

cat("\n===== SECTION 7: Hypotheses for Objective 2 =====\n")

obj2_hyp <- c(
  "Objective 2: Examine whether compensation and career growth factors are associated with attrition.",
  "1. Monthly Income vs Attrition",
  "   H0: There is no significant difference in Monthly Income between employees who left and employees who stayed.",
  "   H1: There is a significant difference in Monthly Income between employees who left and employees who stayed.",
  "2. Job Level vs Attrition",
  "   H0: There is no significant difference in Job Level between employees who left and employees who stayed.",
  "   H1: There is a significant difference in Job Level between employees who left and employees who stayed.",
  "3. Years at Company vs Attrition",
  "   H0: There is no significant difference in Years at Company between employees who left and employees who stayed.",
  "   H1: There is a significant difference in Years at Company between employees who left and employees who stayed.",
  "4. Years Since Last Promotion vs Attrition",
  "   H0: There is no significant difference in Years Since Last Promotion between employees who left and employees who stayed.",
  "   H1: There is a significant difference in Years Since Last Promotion between employees who left and employees who stayed."
)
cat(paste(obj2_hyp, collapse = "\n"), "\n")
write_lines_safe(obj2_hyp, "03_obj2_hypotheses.txt")

# =============================================================================
# SECTION 8: Objective 2 Analysis
# =============================================================================

cat("\n===== SECTION 8: Objective 2 - Compensation and Career Growth =====\n")

# Hypotheses for Analysis 2-1
# H0: There is no significant difference in MonthlyIncome between employees who left and employees who stayed.
# H1: There is a significant difference in MonthlyIncome between employees who left and employees who stayed.
# Analysis 2-1: Does MonthlyIncome differ between employees who left and stayed?

inc_wx <- safe_wilcox(Monthlyincome ~ Attrition, data = ec_analysis)
jl_wx <- safe_wilcox(Joblevel ~ Attrition, data = ec_analysis)
yac_wx <- safe_wilcox(Yearsatcompany ~ Attrition, data = ec_analysis)
pro_wx <- safe_wilcox(Yearssincelastpromotion ~ Attrition, data = ec_analysis)

p_inc <- ggplot2::ggplot(ec_analysis, ggplot2::aes(x = Attrition, y = Monthlyincome, fill = Attrition)) +
  ggplot2::geom_violin(trim = FALSE, alpha = 0.52, linewidth = 0.4, na.rm = TRUE) +
  ggplot2::geom_boxplot(width = 0.14, fill = "white", colour = "grey25", outlier.shape = NA, na.rm = TRUE) +
  ggplot2::scale_fill_manual(values = PAL_OBJ2, guide = "none") +
  ggplot2::scale_y_continuous(labels = scales::comma) +
  ggplot2::labs(
    title = "Obj 2 - Analysis 1: Monthly Income by Attrition",
    subtitle = paste0(sig_label(inc_wx$p.value), " | ", decision_label(inc_wx$p.value), "\n",
                      median_comparison_text(
                        ec_analysis$Monthlyincome[ec_analysis$Attrition == "No"],
                        ec_analysis$Monthlyincome[ec_analysis$Attrition == "Yes"],
                        "Employees who left had a higher median monthly income",
                        "Employees who left had a lower median monthly income",
                        "Median monthly income was similar across attrition groups"
                      )),
    x = "Attrition Status",
    y = "Monthly Income"
  ) +
  theme_report()

print(p_inc)
save_fig(p_inc, "obj2_1_income_violin.png", 9, 6.5)

# Hypotheses for Analysis 2-2
# H0: There is no significant difference in JobLevel between employees who left and employees who stayed.
# H1: There is a significant difference in JobLevel between employees who left and employees who stayed.
# Analysis 2-2: Does JobLevel differ between employees who left and stayed?

p_jl <- ggplot2::ggplot(ec_analysis, ggplot2::aes(x = Attrition, y = Joblevel, fill = Attrition)) +
  ggplot2::geom_boxplot(width = 0.46, alpha = 0.80, outlier.colour = "grey55", outlier.size = 1.3, na.rm = TRUE) +
  ggplot2::scale_fill_manual(values = PAL_OBJ2, guide = "none") +
  ggplot2::scale_y_continuous(breaks = 1:5) +
  ggplot2::labs(
    title = "Obj 2 - Analysis 2: Job Level by Attrition",
    subtitle = paste0(sig_label(jl_wx$p.value), " | ", decision_label(jl_wx$p.value), "\n",
                      median_comparison_text(
                        ec_analysis$Joblevel[ec_analysis$Attrition == "No"],
                        ec_analysis$Joblevel[ec_analysis$Attrition == "Yes"],
                        "Employees who left held higher job levels on average",
                        "Employees who left held lower job levels on average",
                        "Job levels were similar across attrition groups"
                      )),
    x = "Attrition Status",
    y = "Job Level"
  ) +
  theme_report()

print(p_jl)
save_fig(p_jl, "obj2_2_joblevel_boxplot.png", 9, 6.5)

# Hypotheses for Analysis 2-3
# H0: There is no significant difference in YearsAtCompany between employees who left and employees who stayed.
# H1: There is a significant difference in YearsAtCompany between employees who left and employees who stayed.
# Analysis 2-3: Does YearsAtCompany differ between employees who left and stayed?

p_yac <- ggplot2::ggplot(ec_analysis, ggplot2::aes(x = Attrition, y = Yearsatcompany, fill = Attrition, colour = Attrition)) +
  ggplot2::geom_jitter(width = 0.22, alpha = 0.15, size = 1, shape = 16, na.rm = TRUE) +
  ggplot2::geom_boxplot(width = 0.44, alpha = 0.80, outlier.shape = NA, colour = "grey25", na.rm = TRUE) +
  ggplot2::scale_fill_manual(values = PAL_OBJ2, guide = "none") +
  ggplot2::scale_colour_manual(values = PAL_OBJ2, guide = "none") +
  ggplot2::labs(
    title = "Obj 2 - Analysis 3: Years at Company by Attrition",
    subtitle = paste0(sig_label(yac_wx$p.value), " | ", decision_label(yac_wx$p.value), "\n",
                      median_comparison_text(
                        ec_analysis$Yearsatcompany[ec_analysis$Attrition == "No"],
                        ec_analysis$Yearsatcompany[ec_analysis$Attrition == "Yes"],
                        "Employees who left had more years with the organisation",
                        "Employees who left had fewer years with the organisation",
                        "Tenure was similar across attrition groups"
                      )),
    x = "Attrition Status",
    y = "Years at Company"
  ) +
  theme_report()

print(p_yac)
save_fig(p_yac, "obj2_3_tenure_boxplot.png", 9, 6.5)

# Hypotheses for Analysis 2-4
# H0: There is no significant difference in YearsSinceLastPromotion between employees who left and employees who stayed.
# H1: There is a significant difference in YearsSinceLastPromotion between employees who left and employees who stayed.
# Analysis 2-4: Does YearsSinceLastPromotion differ between employees who left and stayed?

p_pro <- ggplot2::ggplot(ec_analysis, ggplot2::aes(x = Attrition, y = Yearssincelastpromotion, fill = Attrition, colour = Attrition)) +
  ggplot2::geom_jitter(width = 0.22, alpha = 0.15, size = 1, shape = 16, na.rm = TRUE) +
  ggplot2::geom_boxplot(width = 0.44, alpha = 0.80, outlier.shape = NA, colour = "grey25", na.rm = TRUE) +
  ggplot2::scale_fill_manual(values = PAL_OBJ2, guide = "none") +
  ggplot2::scale_colour_manual(values = PAL_OBJ2, guide = "none") +
  ggplot2::labs(
    title = "Obj 2 - Analysis 4: Years Since Last Promotion by Attrition",
    subtitle = paste0(sig_label(pro_wx$p.value), " | ", decision_label(pro_wx$p.value), "\n",
                      median_comparison_text(
                        ec_analysis$Yearssincelastpromotion[ec_analysis$Attrition == "No"],
                        ec_analysis$Yearssincelastpromotion[ec_analysis$Attrition == "Yes"],
                        "Employees who left had more years since their last promotion",
                        "Employees who left had fewer years since their last promotion",
                        "Promotion recency was similar across attrition groups"
                      )),
    x = "Attrition Status",
    y = "Years Since Last Promotion"
  ) +
  theme_report()

print(p_pro)
save_fig(p_pro, "obj2_4_promotion_boxplot.png", 9, 6.5)

obj2_sum <- data.frame(
  Objective = "Objective 2 - Compensation and Career Growth",
  Analysis = c("Monthly Income", "Job Level", "Years at Company", "Years Since Last Promotion"),
  Test = rep("Wilcoxon", 4),
  Why_Test = rep("The variable is numeric/ordinal and normality was not assumed.", 4),
  P_Value = round(c(inc_wx$p.value, jl_wx$p.value, yac_wx$p.value, pro_wx$p.value), 6),
  Decision = c(decision_label(inc_wx$p.value), decision_label(jl_wx$p.value), decision_label(yac_wx$p.value), decision_label(pro_wx$p.value)),
  Median_No = c(
    median(ec_analysis$Monthlyincome[ec_analysis$Attrition == "No"], na.rm = TRUE),
    median(ec_analysis$Joblevel[ec_analysis$Attrition == "No"], na.rm = TRUE),
    median(ec_analysis$Yearsatcompany[ec_analysis$Attrition == "No"], na.rm = TRUE),
    median(ec_analysis$Yearssincelastpromotion[ec_analysis$Attrition == "No"], na.rm = TRUE)
  ),
  Median_Yes = c(
    median(ec_analysis$Monthlyincome[ec_analysis$Attrition == "Yes"], na.rm = TRUE),
    median(ec_analysis$Joblevel[ec_analysis$Attrition == "Yes"], na.rm = TRUE),
    median(ec_analysis$Yearsatcompany[ec_analysis$Attrition == "Yes"], na.rm = TRUE),
    median(ec_analysis$Yearssincelastpromotion[ec_analysis$Attrition == "Yes"], na.rm = TRUE)
  )
)
write.csv(obj2_sum, file.path(output_dir, "obj2_summary.csv"), row.names = FALSE)

# =============================================================================
# SECTION 9: Hypotheses for Objective 3
# =============================================================================

# ============================================================
# Contributor C
# Objective 3: To examine whether workplace experience factors are associated with attrition
#
# Analysis 3-1: Does JobSatisfaction affect employee attrition?
# Analysis 3-2: Does WorkLifeBalance affect employee attrition?
# Analysis 3-3: Does EnvironmentSatisfaction differ between employees who left and stayed?
# Analysis 3-4: Does RelationshipSatisfaction affect employee attrition?
# EXTRA FEATURE 9: Risk Segmentation
# EXTRA FEATURE 10: Top High-Risk Employees in Test Set
# ============================================================

cat("\n===== SECTION 9: Hypotheses for Objective 3 =====\n")

obj3_hyp <- c(
  "Objective 3: Examine whether workplace experience factors are associated with attrition.",
  "1. Job Satisfaction vs Attrition",
  "   H0: There is no significant association between Job Satisfaction and Attrition.",
  "   H1: There is a significant association between Job Satisfaction and Attrition.",
  "2. Work-Life Balance vs Attrition",
  "   H0: There is no significant association between Work-Life Balance and Attrition.",
  "   H1: There is a significant association between Work-Life Balance and Attrition.",
  "3. Environment Satisfaction vs Attrition",
  "   H0: There is no significant difference in Environment Satisfaction between employees who left and employees who stayed.",
  "   H1: There is a significant difference in Environment Satisfaction between employees who left and employees who stayed.",
  "4. Relationship Satisfaction vs Attrition",
  "   H0: There is no significant association between Relationship Satisfaction and Attrition.",
  "   H1: There is a significant association between Relationship Satisfaction and Attrition."
)
cat(paste(obj3_hyp, collapse = "\n"), "\n")
write_lines_safe(obj3_hyp, "04_obj3_hypotheses.txt")

# =============================================================================
# SECTION 10: Objective 3 Analysis
# =============================================================================

cat("\n===== SECTION 10: Objective 3 - Workplace Experience =====\n")

# Hypotheses for Analysis 3-1
# H0: There is no significant association between JobSatisfaction and Attrition.
# H1: There is a significant association between JobSatisfaction and Attrition.
# Analysis 3-1: Does JobSatisfaction affect employee attrition?

js_tbl <- table(ec_analysis$Jobsatisfaction, ec_analysis$Attrition)
js_chi <- safe_chi(js_tbl)
js_df <- tidy_pct(js_tbl, "JobSat")
js_df$JobSat <- factor(js_df$JobSat, levels = c("1", "2", "3", "4"), labels = c("1\nLow", "2\nMedium", "3\nHigh", "4\nVery High"))

p_js <- ggplot2::ggplot(js_df, ggplot2::aes(x = JobSat, y = RowPct, fill = Attrition)) +
  ggplot2::geom_col(position = ggplot2::position_dodge(0.72), width = 0.64, colour = "white", linewidth = 0.3) +
  ggplot2::geom_text(ggplot2::aes(label = paste0(RowPct, "%")), position = ggplot2::position_dodge(0.72), vjust = -0.4, size = 3.6, fontface = "bold") +
  ggplot2::scale_fill_manual(values = PAL_OBJ3) +
  ggplot2::scale_y_continuous(limits = c(0, 105), labels = function(x) paste0(x, "%")) +
  ggplot2::labs(
    title = "Obj 3 - Analysis 1: Attrition by Job Satisfaction Level",
    subtitle = paste0(sig_label(js_chi$p.value), " | ", decision_label(js_chi$p.value), "\n", top_attrition_text(js_tbl)),
    x = "Job Satisfaction Level",
    y = "Percentage of Employees (%)",
    fill = "Attrition"
  ) +
  theme_report()

print(p_js)
save_fig(p_js, "obj3_1_jobsat_grouped_bar.png", 10, 6.5)

# Hypotheses for Analysis 3-2
# H0: There is no significant association between WorkLifeBalance and Attrition.
# H1: There is a significant association between WorkLifeBalance and Attrition.
# Analysis 3-2: Does WorkLifeBalance affect employee attrition?

wlb_tbl <- table(ec_analysis$Worklifebalance, ec_analysis$Attrition)
wlb_chi <- safe_chi(wlb_tbl)
wlb_df <- tidy_pct(wlb_tbl, "WLB")
wlb_df$WLB <- factor(wlb_df$WLB, levels = c("1", "2", "3", "4"), labels = c("1 Bad", "2 Good", "3 Better", "4 Best"))

p_wlb <- ggplot2::ggplot(wlb_df, ggplot2::aes(x = WLB, y = RowPct, fill = Attrition)) +
  ggplot2::geom_col(position = "stack", width = 0.56, colour = "white", linewidth = 0.4) +
  ggplot2::geom_text(ggplot2::aes(label = ifelse(RowPct > 4, paste0(RowPct, "%"), "")), position = ggplot2::position_stack(vjust = 0.5), size = 4, fontface = "bold", colour = "white") +
  ggplot2::scale_fill_manual(values = PAL_OBJ3) +
  ggplot2::scale_y_continuous(labels = function(x) paste0(x, "%")) +
  ggplot2::labs(
    title = "Obj 3 - Analysis 2: Attrition by Work-Life Balance Level",
    subtitle = paste0(sig_label(wlb_chi$p.value), " | ", decision_label(wlb_chi$p.value), "\n", top_attrition_text(wlb_tbl)),
    x = "Work-Life Balance Level",
    y = "Percentage of Employees (%)",
    fill = "Attrition"
  ) +
  theme_report()

print(p_wlb)
save_fig(p_wlb, "obj3_2_wlb_stacked.png", 10, 6.5)

# Hypotheses for Analysis 3-3
# H0: There is no significant difference in EnvironmentSatisfaction between employees who left and employees who stayed.
# H1: There is a significant difference in EnvironmentSatisfaction between employees who left and employees who stayed.
# Analysis 3-3: Does EnvironmentSatisfaction differ between employees who left and stayed?

env_wx <- safe_wilcox(Environmentsatisfaction ~ Attrition, data = ec_analysis)
p_env <- ggplot2::ggplot(ec_analysis, ggplot2::aes(x = Attrition, y = Environmentsatisfaction, fill = Attrition)) +
  ggplot2::geom_violin(trim = TRUE, alpha = 0.52, linewidth = 0.4, na.rm = TRUE) +
  ggplot2::geom_boxplot(width = 0.13, fill = "white", colour = "grey25", outlier.shape = NA, na.rm = TRUE) +
  ggplot2::scale_fill_manual(values = PAL_OBJ3, guide = "none") +
  ggplot2::scale_y_continuous(breaks = 1:4) +
  ggplot2::labs(
    title = "Obj 3 - Analysis 3: Environment Satisfaction by Attrition",
    subtitle = paste0(sig_label(env_wx$p.value), " | ", decision_label(env_wx$p.value), "\n",
                      median_comparison_text(
                        ec_analysis$Environmentsatisfaction[ec_analysis$Attrition == "No"],
                        ec_analysis$Environmentsatisfaction[ec_analysis$Attrition == "Yes"],
                        "Employees who left reported higher environment satisfaction scores",
                        "Employees who left reported lower environment satisfaction scores",
                        "Environment satisfaction was similar across attrition groups"
                      )),
    x = "Attrition Status",
    y = "Environment Satisfaction Score"
  ) +
  theme_report()

print(p_env)
save_fig(p_env, "obj3_3_envsat_violin.png", 9, 6.5)

# Hypotheses for Analysis 3-4
# H0: There is no significant association between RelationshipSatisfaction and Attrition.
# H1: There is a significant association between RelationshipSatisfaction and Attrition.
# Analysis 3-4: Does RelationshipSatisfaction affect employee attrition?

rel_tbl <- table(ec_analysis$Relationshipsatisfaction, ec_analysis$Attrition)
rel_pct <- prop.table(rel_tbl, margin = 1) * 100
rel_chi <- safe_chi(rel_tbl)

rel_heat <- data.frame(
  Level = factor(rownames(rel_pct), levels = c("1", "2", "3", "4"), labels = c("1 Low", "2 Medium", "3 High", "4 Very High")),
  Attrition = rep(c("No", "Yes"), each = nrow(rel_pct)),
  Percentage = c(rel_pct[, "No"], rel_pct[, "Yes"])
)

p_rel <- ggplot2::ggplot(rel_heat, ggplot2::aes(x = Attrition, y = Level, fill = Percentage)) +
  ggplot2::geom_tile(colour = "white", linewidth = 1.3) +
  ggplot2::geom_text(ggplot2::aes(label = paste0(round(Percentage, 1), "%")), size = 5, fontface = "bold", colour = "white") +
  ggplot2::scale_fill_gradientn(colours = c("#F3E5F5", "#4A148C"), name = "Row %") +
  ggplot2::labs(
    title = "Obj 3 - Analysis 4: Relationship Satisfaction x Attrition",
    subtitle = paste0(sig_label(rel_chi$p.value), " | ", decision_label(rel_chi$p.value), "\nCell values are row percentages"),
    x = "Attrition Status",
    y = "Relationship Satisfaction Level"
  ) +
  theme_report() +
  ggplot2::theme(panel.grid = ggplot2::element_blank())

print(p_rel)
save_fig(p_rel, "obj3_4_relsat_heatmap.png", 9, 6.5)

obj3_sum <- data.frame(
  Objective = "Objective 3 - Workplace Experience",
  Analysis = c("Job Satisfaction", "Work-Life Balance", "Environment Satisfaction", "Relationship Satisfaction"),
  Test = c("Chi-square", "Chi-square", "Wilcoxon", "Chi-square"),
  Why_Test = c(
    "Both variables are categorical/ordinal groups.",
    "Both variables are categorical/ordinal groups.",
    "The variable is ordinal and normality was not assumed.",
    "Both variables are categorical/ordinal groups."
  ),
  P_Value = round(c(js_chi$p.value, wlb_chi$p.value, env_wx$p.value, rel_chi$p.value), 6),
  Decision = c(decision_label(js_chi$p.value), decision_label(wlb_chi$p.value), decision_label(env_wx$p.value), decision_label(rel_chi$p.value)),
  Key_Finding = c(
    top_attrition_text(js_tbl, "shows the highest attrition proportion"),
    top_attrition_text(wlb_tbl, "shows the highest attrition proportion"),
    median_comparison_text(
      ec_analysis$Environmentsatisfaction[ec_analysis$Attrition == "No"],
      ec_analysis$Environmentsatisfaction[ec_analysis$Attrition == "Yes"],
      "Employees who left had higher median environment satisfaction scores",
      "Employees who left had lower median environment satisfaction scores",
      "Median environment satisfaction was similar across attrition groups"
    ),
    top_attrition_text(rel_tbl, "shows the highest attrition proportion")
  )
)
write.csv(obj3_sum, file.path(output_dir, "obj3_summary.csv"), row.names = FALSE)

# =============================================================================
# SECTION 11: Predictive Modelling
# =============================================================================

cat("\n===== SECTION 11: Predictive Modelling =====\n")

yes_idx <- which(ec_model$Attrition == "Yes")
no_idx <- which(ec_model$Attrition == "No")

if (length(yes_idx) == 0 || length(no_idx) == 0) {
  stop("Attrition target must contain both 'Yes' and 'No' classes for modelling.")
}

train_idx <- c(
  sample_class_indices(yes_idx, 0.7),
  sample_class_indices(no_idx, 0.7)
)

train <- ec_model[train_idx, ]
test <- ec_model[-train_idx, ]

for (col in cat_cols) {
  if (!col %in% names(train)) next
  train[[col]] <- factor(train[[col]])
  test[[col]] <- factor(test[[col]], levels = levels(train[[col]]))
}

impute_rules <- fit_imputation(train)
train <- apply_imputation(train, impute_rules)
test <- apply_imputation(test, impute_rules)

const_cols <- sapply(train, function(x) length(unique(na.omit(x))) < 2)
if (any(const_cols)) {
  train <- train[, !const_cols]
  test <- test[, !const_cols]
}

actual <- factor(test$Attrition, levels = c("No", "Yes"))
pos_weight <- sum(train$Attrition == "No") / sum(train$Attrition == "Yes")
obs_weights <- ifelse(train$Attrition == "Yes", pos_weight, 1)

cv_results <- cv_compare_models(train, cat_cols, k = 5, seed = 123)
cv_summary <- aggregate(
  cbind(Accuracy, Balanced_Accuracy, Precision, Recall, Specificity, F1_Score, AUC) ~ Model,
  data = cv_results$fold_metrics,
  FUN = function(x) round(mean(x, na.rm = TRUE), 4)
)
write.csv(cv_results$fold_metrics, file.path(output_dir, "model_cv_fold_metrics.csv"), row.names = FALSE)
write.csv(cv_summary, file.path(output_dir, "model_cv_summary.csv"), row.names = FALSE)
write.csv(cv_results$thresholds, file.path(output_dir, "model_thresholds_by_fold.csv"), row.names = FALSE)

log_threshold <- round(mean(cv_results$thresholds$Threshold[cv_results$thresholds$Model == "Weighted Logistic Regression"], na.rm = TRUE), 2)
tree_threshold <- round(mean(cv_results$thresholds$Threshold[cv_results$thresholds$Model == "Decision Tree"], na.rm = TRUE), 2)

log_mod <- fit_weighted_logistic(train, obs_weights)
log_prob <- predict(log_mod, newdata = test, type = "response")
log_pred <- factor(ifelse(log_prob >= log_threshold, "Yes", "No"), levels = c("No", "Yes"))
log_res <- metrics_from_cm(actual, log_pred, "Weighted Logistic Regression")
log_cm <- log_res$cm
log_met <- log_res$df

tree_mod <- rpart::rpart(
  Attrition ~ ., data = train, method = "class",
  control = rpart::rpart.control(cp = 0.01, minsplit = 20)
)
tree_prob <- predict(tree_mod, newdata = test, type = "prob")[, "Yes"]
tree_pred <- factor(ifelse(tree_prob >= tree_threshold, "Yes", "No"), levels = c("No", "Yes"))
tree_res <- metrics_from_cm(actual, tree_pred, "Decision Tree")
tree_cm <- tree_res$cm
tree_met <- tree_res$df

log_roc <- pROC::roc(as.integer(actual == "Yes"), log_prob, quiet = TRUE)
tree_roc <- pROC::roc(as.integer(actual == "Yes"), tree_prob, quiet = TRUE)
log_auc <- round(pROC::auc(log_roc), 4)
tree_auc <- round(pROC::auc(tree_roc), 4)

model_comp <- rbind(log_met, tree_met)
model_comp$AUC <- c(log_auc, tree_auc)
write.csv(model_comp, file.path(output_dir, "model_performance.csv"), row.names = FALSE)

roc_df <- rbind(
  data.frame(FPR = 1 - log_roc$specificities, TPR = log_roc$sensitivities, Model = paste0("Weighted Logistic Regression (AUC = ", log_auc, ")")),
  data.frame(FPR = 1 - tree_roc$specificities, TPR = tree_roc$sensitivities, Model = paste0("Decision Tree (AUC = ", tree_auc, ")"))
)

p_roc <- ggplot2::ggplot(roc_df, ggplot2::aes(x = FPR, y = TPR, colour = Model)) +
  ggplot2::geom_line(linewidth = 1.15) +
  ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey60", linewidth = 0.7) +
  ggplot2::scale_colour_manual(values = c("#1F77B4", "#D62728")) +
  ggplot2::scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
  ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  ggplot2::labs(
    title = "Predictive Models: ROC Curves",
    subtitle = paste0("5-fold cross-validation used for threshold tuning | Logistic threshold = ", log_threshold, " | Tree threshold = ", tree_threshold),
    x = "False Positive Rate",
    y = "True Positive Rate",
    colour = "Model"
  ) +
  theme_report()

print(p_roc)
save_fig(p_roc, "model_1_roc_curves.png", 11, 7.5)

make_cm_plot <- function(cm, title, low, high) {
  df <- as.data.frame(cm)
  df$Pct <- round(df$Freq / sum(df$Freq) * 100, 1)

  ggplot2::ggplot(df, ggplot2::aes(x = Predicted, y = Actual, fill = Freq)) +
    ggplot2::geom_tile(colour = "white", linewidth = 1.5) +
    ggplot2::geom_text(ggplot2::aes(label = paste0(Freq, "\n(", Pct, "%)")), size = 5.2, fontface = "bold", colour = "white") +
    ggplot2::scale_fill_gradientn(colours = c(low, high), guide = "none") +
    ggplot2::labs(title = title, x = "Predicted Class", y = "Actual Class") +
    theme_report() +
    ggplot2::theme(panel.grid = ggplot2::element_blank())
}

p_cm_log <- make_cm_plot(log_cm, "Weighted Logistic Regression", "#E8F5E9", "#1B5E20")
p_cm_tree <- make_cm_plot(tree_cm, "Decision Tree", "#E3F2FD", "#0D47A1")

print(p_cm_log)
print(p_cm_tree)
save_fig(p_cm_log, "model_2a_cm_logistic.png", 8, 5.5)
save_fig(p_cm_tree, "model_2b_cm_tree.png", 8, 5.5)

met_long <- data.frame(
  Model = rep(c("Weighted Logistic Regression", "Decision Tree"), each = 5),
  Metric = rep(c("Accuracy", "Balanced Accuracy", "Precision", "Recall", "F1 Score"), 2),
  Value = c(
    log_met$Accuracy, log_met$Balanced_Accuracy, log_met$Precision, log_met$Recall, log_met$F1_Score,
    tree_met$Accuracy, tree_met$Balanced_Accuracy, tree_met$Precision, tree_met$Recall, tree_met$F1_Score
  )
)

met_long$Metric <- factor(met_long$Metric, levels = c("Accuracy", "Balanced Accuracy", "Precision", "Recall", "F1 Score"))

p_met <- ggplot2::ggplot(met_long, ggplot2::aes(x = Metric, y = Value, fill = Model)) +
  ggplot2::geom_col(position = ggplot2::position_dodge(0.72), width = 0.64, colour = "white", linewidth = 0.3) +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("%.3f", Value)), position = ggplot2::position_dodge(0.72), vjust = -0.4, size = 3.7, fontface = "bold") +
  ggplot2::scale_fill_manual(values = c("Weighted Logistic Regression" = "#1F77B4", "Decision Tree" = "#D62728")) +
  ggplot2::scale_y_continuous(limits = c(0, 1.15)) +
  ggplot2::labs(
    title = "Predictive Models: Performance Metrics Comparison",
    subtitle = paste0("AUC - Weighted Logistic Regression: ", log_auc, " | Decision Tree: ", tree_auc),
    x = "Evaluation Metric",
    y = "Score (0 - 1)",
    fill = "Model"
  ) +
  theme_report()

print(p_met)
save_fig(p_met, "model_3_metrics_comparison.png", 11, 7)

png(file.path(figure_dir, "model_4_tree_diagram.png"), width = 1900, height = 1100, res = 120, bg = "white")
rpart.plot::rpart.plot(
  tree_mod,
  type = 4,
  extra = 101,
  under = TRUE,
  cex = 0.80,
  box.palette = "GnBu",
  main = "Decision Tree - Employee Attrition Prediction"
)
dev.off()

best_model <- ifelse(log_met$F1_Score >= tree_met$F1_Score, "Weighted Logistic Regression", "Decision Tree")
best_f1 <- max(log_met$F1_Score, tree_met$F1_Score, na.rm = TRUE)
best_auc <- ifelse(best_model == "Weighted Logistic Regression", log_auc, tree_auc)

# =============================================================================
# SECTION 15: Extra Feature 7 - Decision Tree Variable Importance
# =============================================================================

cat("\n===== SECTION 15: Extra Feature 7 - Decision Tree Variable Importance =====\n")

# EXTRA FEATURE 7 under Objective 2: Decision Tree Variable Importance

if (length(tree_mod$variable.importance) > 0) {
  vi <- data.frame(
    Variable = names(tree_mod$variable.importance),
    Importance = as.numeric(tree_mod$variable.importance)
  )
  vi <- vi[order(-vi$Importance), ]
  vi$Importance <- round(vi$Importance / sum(vi$Importance) * 100, 2)
  vi$Label <- ifelse(vi$Variable %in% names(readable), readable[vi$Variable], vi$Variable)
  rownames(vi) <- NULL
  write.csv(vi, file.path(output_dir, "extra7_variable_importance.csv"), row.names = FALSE)

  vi_top <- vi[seq_len(min(15, nrow(vi))), ]
  p_vi <- ggplot2::ggplot(vi_top, ggplot2::aes(x = reorder(Label, Importance), y = Importance, fill = Importance)) +
    ggplot2::geom_col(width = 0.7, colour = NA) +
    ggplot2::geom_text(ggplot2::aes(label = paste0(Importance, "%")), hjust = -0.12, size = 3.8, fontface = "bold") +
    ggplot2::coord_flip() +
    ggplot2::scale_fill_gradientn(colours = c("#E8F5E9", "#1B5E20"), name = "Importance %") +
    ggplot2::scale_y_continuous(limits = c(0, max(vi_top$Importance) * 1.28), labels = function(x) paste0(x, "%")) +
    ggplot2::labs(
      title = "Extra Feature 7: Top Variable Importances",
      subtitle = "Relative contribution based on decision tree impurity reduction",
      x = NULL,
      y = "Importance (%)"
    ) +
    theme_report()

  print(p_vi)
  save_fig(p_vi, "extra7_variable_importance.png", 13, 8.5)
}

# =============================================================================
# SECTION 16: Extra Feature 8 - Department and Overtime Risk Matrix
# =============================================================================

cat("\n===== SECTION 16: Extra Feature 8 - Department and Overtime Risk Matrix =====\n")

# EXTRA FEATURE 8 under Objective 2: Department and Overtime Risk Matrix

risk_matrix <- aggregate(
  list(AttritionRate = as.numeric(ec_analysis$Attrition == "Yes") * 100),
  by = list(Department = ec_analysis$Department, OverTime = ec_analysis$Overtime),
  FUN = function(x) round(mean(x, na.rm = TRUE), 1)
)
risk_matrix$Department <- factor(risk_matrix$Department, levels = c("Human Resources", "Research & Development", "Sales"))
write.csv(risk_matrix, file.path(output_dir, "extra8_department_overtime_risk_matrix.csv"), row.names = FALSE)

p_risk_matrix <- ggplot2::ggplot(risk_matrix, ggplot2::aes(x = OverTime, y = Department, fill = AttritionRate)) +
  ggplot2::geom_tile(colour = "white", linewidth = 1.4) +
  ggplot2::geom_text(ggplot2::aes(label = paste0(AttritionRate, "%")), colour = "white", fontface = "bold", size = 5) +
  ggplot2::scale_fill_gradientn(colours = c("#FFF3E0", "#BF360C"), name = "Attrition %") +
  ggplot2::labs(
    title = "Extra Feature 8: Attrition Risk Matrix",
    subtitle = "Attrition rate by department and overtime combination",
    x = "Overtime Status",
    y = "Department"
  ) +
  theme_report() +
  ggplot2::theme(panel.grid = ggplot2::element_blank())

print(p_risk_matrix)
save_fig(p_risk_matrix, "extra8_department_overtime_risk_matrix.png", 9.5, 6.5)

# =============================================================================
# SECTION 14: Extra Feature 9 - Risk Segmentation
# =============================================================================

cat("\n===== SECTION 14: Extra Feature 9 - Risk Segmentation =====\n")

# EXTRA FEATURE 9 under Objective 3: Risk Segmentation

risk_df <- data.frame(
  ActualAttrition = actual,
  PredictedProbability = round(log_prob, 4)
)
risk_df$RiskBand <- cut(
  risk_df$PredictedProbability,
  breaks = c(-Inf, 0.30, 0.60, Inf),
  labels = c("Low Risk", "Medium Risk", "High Risk")
)

risk_summary <- as.data.frame(table(risk_df$RiskBand, risk_df$ActualAttrition))
names(risk_summary) <- c("RiskBand", "ActualAttrition", "Count")
risk_summary$RowPct <- ave(risk_summary$Count, risk_summary$RiskBand, FUN = function(x) round(x / sum(x) * 100, 1))
write.csv(risk_df, file.path(output_dir, "extra9_risk_scores_test_set.csv"), row.names = FALSE)
write.csv(risk_summary, file.path(output_dir, "extra9_risk_band_summary.csv"), row.names = FALSE)

p_risk <- ggplot2::ggplot(risk_summary, ggplot2::aes(x = RiskBand, y = RowPct, fill = ActualAttrition)) +
  ggplot2::geom_col(position = "stack", width = 0.6, colour = "white", linewidth = 0.4) +
  ggplot2::geom_text(ggplot2::aes(label = ifelse(RowPct > 4, paste0(RowPct, "%"), "")), position = ggplot2::position_stack(vjust = 0.5), colour = "white", fontface = "bold", size = 4) +
  ggplot2::scale_fill_manual(values = PAL_MAIN) +
  ggplot2::scale_y_continuous(labels = function(x) paste0(x, "%")) +
  ggplot2::labs(
    title = "Extra Feature 9: Attrition Risk Segmentation",
    subtitle = "Risk bands are based on weighted logistic regression predicted probabilities",
    x = "Predicted Risk Band",
    y = "Percentage of Employees (%)",
    fill = "Actual Attrition"
  ) +
  theme_report()

print(p_risk)
save_fig(p_risk, "extra9_risk_segmentation.png", 10, 6.5)

# =============================================================================
# SECTION 17: Extra Feature 10 - Top High-Risk Employees in Test Set
# =============================================================================

cat("\n===== SECTION 17: Extra Feature 10 - Top High-Risk Employees in Test Set =====\n")

# EXTRA FEATURE 10 under Objective 3: Top High-Risk Employees in Test Set

high_risk_cols <- intersect(
  c("Age", "Department", "Jobrole", "Monthlyincome", "Overtime", "Worklifebalance", "Joblevel", "Yearsatcompany"),
  names(test)
)

high_risk_cases <- test[order(-log_prob), high_risk_cols, drop = FALSE]
high_risk_cases$PredictedProbability <- round(sort(log_prob, decreasing = TRUE), 4)
high_risk_cases$ActualAttrition <- actual[order(-log_prob)]
high_risk_cases <- head(high_risk_cases, 15)
write.csv(high_risk_cases, file.path(output_dir, "extra10_top_high_risk_cases.csv"), row.names = FALSE)

top_risk_plot_df <- data.frame(
  Case = factor(seq_len(nrow(high_risk_cases)), levels = seq_len(nrow(high_risk_cases))),
  PredictedProbability = high_risk_cases$PredictedProbability,
  ActualAttrition = high_risk_cases$ActualAttrition
)

p_top_risk <- ggplot2::ggplot(top_risk_plot_df, ggplot2::aes(x = Case, y = PredictedProbability, fill = ActualAttrition)) +
  ggplot2::geom_col(width = 0.72, colour = "white") +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", PredictedProbability)), vjust = -0.35, size = 3.5, fontface = "bold") +
  ggplot2::scale_fill_manual(values = PAL_MAIN) +
  ggplot2::scale_y_continuous(limits = c(0, 1.08), labels = function(x) sprintf("%.2f", x)) +
  ggplot2::labs(
    title = "Extra Feature 10: Highest Predicted Attrition Risks",
    subtitle = "Top 15 highest-risk employees in the test set from weighted logistic regression",
    x = "Ranked Test Cases",
    y = "Predicted Attrition Probability",
    fill = "Actual Attrition"
  ) +
  theme_report()

print(p_top_risk)
save_fig(p_top_risk, "extra10_top_high_risk_cases.png", 11, 6.5)

# =============================================================================
# SECTION 18: Master Summary
# =============================================================================

cat("\n===== SECTION 18: Master Summary =====\n")

master_tbl <- data.frame(
  Objective = c(rep("Obj 1 - Work Conditions", 4), rep("Obj 2 - Career & Compensation", 4), rep("Obj 3 - Workplace Experience", 4)),
  Member = c(rep("Contributor A", 4), rep("Contributor B", 4), rep("Contributor C", 4)),
  Analysis = c(
    "OverTime vs Attrition",
    "Business Travel vs Attrition",
    "Department vs Attrition",
    "Distance From Home vs Attrition",
    "Monthly Income vs Attrition",
    "Job Level vs Attrition",
    "Years at Company vs Attrition",
    "Years Since Last Promotion vs Attrition",
    "Job Satisfaction vs Attrition",
    "Work-Life Balance vs Attrition",
    "Environment Satisfaction vs Attrition",
    "Relationship Satisfaction vs Attrition"
  ),
  Test = c("Chi-square", "Chi-square", "Chi-square", "Wilcoxon", rep("Wilcoxon", 4), "Chi-square", "Chi-square", "Wilcoxon", "Chi-square"),
  P_Value = round(c(ot_chi$p.value, bt_chi$p.value, dept_chi$p.value, dist_wx$p.value, inc_wx$p.value, jl_wx$p.value, yac_wx$p.value, pro_wx$p.value, js_chi$p.value, wlb_chi$p.value, env_wx$p.value, rel_chi$p.value), 6),
  Decision = c(
    decision_label(ot_chi$p.value), decision_label(bt_chi$p.value), decision_label(dept_chi$p.value), decision_label(dist_wx$p.value),
    decision_label(inc_wx$p.value), decision_label(jl_wx$p.value), decision_label(yac_wx$p.value), decision_label(pro_wx$p.value),
    decision_label(js_chi$p.value), decision_label(wlb_chi$p.value), decision_label(env_wx$p.value), decision_label(rel_chi$p.value)
  ),
  Interpretation = c(
    paste0("Odds Ratio = ", or_ot, "; ", ifelse(ot_pct["Yes", "Yes"] > ot_pct["No", "Yes"], "the overtime group shows a higher attrition rate", "the non-overtime group shows a higher attrition rate")),
    top_attrition_text(bt_tbl, "has the highest attrition proportion"),
    top_attrition_text(dept_tbl),
    median_comparison_text(
      ec_analysis$Distancefromhome[ec_analysis$Attrition == "No"],
      ec_analysis$Distancefromhome[ec_analysis$Attrition == "Yes"],
      "Employees who left had a higher median distance from home",
      "Employees who left had a lower median distance from home",
      "Median distance from home was similar across attrition groups"
    ),
    median_comparison_text(
      ec_analysis$Monthlyincome[ec_analysis$Attrition == "No"],
      ec_analysis$Monthlyincome[ec_analysis$Attrition == "Yes"],
      "Employees who left had a higher median monthly income",
      "Employees who left had a lower median monthly income",
      "Median monthly income was similar across attrition groups"
    ),
    median_comparison_text(
      ec_analysis$Joblevel[ec_analysis$Attrition == "No"],
      ec_analysis$Joblevel[ec_analysis$Attrition == "Yes"],
      "Employees who left held higher job levels on average",
      "Employees who left held lower job levels on average",
      "Job levels were similar across attrition groups"
    ),
    median_comparison_text(
      ec_analysis$Yearsatcompany[ec_analysis$Attrition == "No"],
      ec_analysis$Yearsatcompany[ec_analysis$Attrition == "Yes"],
      "Employees who left had more years with the organisation",
      "Employees who left had fewer years with the organisation",
      "Tenure was similar across attrition groups"
    ),
    median_comparison_text(
      ec_analysis$Yearssincelastpromotion[ec_analysis$Attrition == "No"],
      ec_analysis$Yearssincelastpromotion[ec_analysis$Attrition == "Yes"],
      "Employees who left had more years since their last promotion",
      "Employees who left had fewer years since their last promotion",
      "Promotion recency was similar across attrition groups"
    ),
    top_attrition_text(js_tbl, "shows the highest attrition proportion"),
    top_attrition_text(wlb_tbl, "shows the highest attrition proportion"),
    median_comparison_text(
      ec_analysis$Environmentsatisfaction[ec_analysis$Attrition == "No"],
      ec_analysis$Environmentsatisfaction[ec_analysis$Attrition == "Yes"],
      "Employees who left had higher median environment satisfaction scores",
      "Employees who left had lower median environment satisfaction scores",
      "Median environment satisfaction was similar across attrition groups"
    ),
    top_attrition_text(rel_tbl, "shows the highest attrition proportion")
  )
)
write.csv(master_tbl, file.path(output_dir, "final_master_summary.csv"), row.names = FALSE)

# =============================================================================
# SECTION 19: Conclusion, Recommendations, and Limitations
# =============================================================================

cat("\n===== SECTION 19: Conclusion, Recommendations, and Limitations =====\n")

conclusion_lines <- c(
  "=========================================================",
  "EMPLOYEE ATTRITION - KEY FINDINGS (Group 20)",
  "=========================================================",
  "",
  paste0("Dataset: ", nrow(ec_analysis), " employees | Attrition rate: ", att_rate_raw["Yes"], "%"),
  paste0("Recommended model: ", best_model, " | Best F1 = ", best_f1, " | Best AUC = ", best_auc),
  paste0("Thresholds selected from 5-fold CV: logistic = ", log_threshold, " | tree = ", tree_threshold),
  "",
  "Key conclusions:",
  "- Work-condition factors such as overtime and travel patterns should be reviewed as potential attrition signals.",
  "- Compensation and career-growth variables provide useful retention insight, especially income, job level, tenure, and promotion timing.",
  "- Workplace experience factors such as job satisfaction, work-life balance, and relationship satisfaction remain important in explaining attrition differences.",
  "",
  "Recommendations:",
  "- Review overtime and workload allocation for teams with elevated attrition risk.",
  "- Monitor promotion pathways and retention plans for lower-tenure or lower-paid staff segments.",
  "- Use the predictive model as an HR decision-support tool rather than an automatic decision-maker.",
  "",
  "Limitations:",
  "- The dataset required substantial cleaning and categorical standardisation.",
  "- Some categories had small counts, so chi-square findings should be interpreted with care.",
  "- Statistical association does not imply causation.",
  "- The target is imbalanced, so recall, F1, and AUC are more informative than accuracy alone."
)

write_lines_safe(conclusion_lines, "final_report_notes.txt")

cat("\n===== Outputs saved =====\n")
cat("Figures:\n")
print(list.files(figure_dir))
cat("\nOutputs:\n")
print(list.files(output_dir))
cat("\nScript completed - Group 20\n")
