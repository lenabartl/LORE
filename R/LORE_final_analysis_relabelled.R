# ============================================================
# mtr_results_table_stepwise.R
#
# Same analysis as mtr_results_table.R, restructured so every step can be
# run on its own (Ctrl/Cmd + Enter, section by section) and every plot is
# printed to the Plots pane as well as saved.
#
#   Sections 0-3 : load + prepare data (run once, all runs)
#   PART A       : per-run analysis  -> set run_a below, then run A1, A2, ...
#   PART B       : comparison of two runs -> set comparison in B0
#                  ("language": run1 vs run2, "model": run1 vs run3)
#
# Tip: in RStudio, use the arrows in the Plots / Viewer pane to page back
#      through earlier plots and gt tables.
# ============================================================

library(data.table)
library(ggplot2)
library(scales)
library(broom)
library(lme4)              # mixed-effects logistic regression (case level)
library(marginaleffects)   # average marginal effects for the mixed model
has_gt <- requireNamespace("gt", quietly = TRUE)   # gt tables are skipped if gt isn't installed

lore_dir    <- "~/Desktop/LORE"
figures_dir <- file.path(lore_dir, "figures")
tables_dir  <- file.path(lore_dir, "tables")
dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tables_dir,  recursive = TRUE, showWarnings = FALSE)

# set to FALSE to only look at plots/tables without overwriting files on disk
save_output <- TRUE

# name of the model used in run3 (new model, German prompts) -- used in labels.
# only needed the first time, when run3 is added to run_registry.csv
run3_llm <- "qwen3.6:latest"

role_colors <- c("role_0" = "blue", "role_1" = "skyblue", "role_2" = "pink", "role_3" = "magenta")
ex_levels   <- c("no_examples", "one_example", "three_examples")

# short labels for prompt add-ons, used in plots and tables instead of the full names
addon_levels     <- c("B", "S", "R", "I", "SR", "SI", "RI", "SRI")
example_labels   <- c(no_examples = "No examples", one_example = "One example", three_examples = "Three examples")
example_suffix   <- c(no_examples = "", one_example = " +1ex", three_examples = " +3ex")
component_labels <- c(step_by_step = "Step-by-step", rules = "Rules", Instructions = "Instructions",
                      one_example = "One example", three_examples = "Three examples")
# ---- display names: categories, roles, runs ----
# categories are recoded so that a-f follows the priority ranking
# (old e > a > b > c > f > d  ->  new a > b > c > d > e > f).
# The files on disk (results, reference_standard.csv) keep the OLD letters;
# recoding happens once, in section 1, right after loading.
cat_recode <- c(e = "a", a = "b", b = "c", c = "d", f = "e", d = "f")   # old -> new
recode_cat <- function(x) ifelse(x %in% names(cat_recode), unname(cat_recode[x]), x)

role_names <- c(role_0 = "No Role", role_1 = "Data Abstractor Role",
                role_2 = "ID Physician Role", role_3 = "Coding Specialist Role")
role_lab   <- function(x) unname(ifelse(x %in% names(role_names), role_names[x], x))

run_names <- c(run1 = "Primary Run", run2 = "Language Run", run3 = "Model Run")
llm_names <- c("gpt-oss:120b" = "gpt-oss:120b", "qwen3.6:latest" = "Qwen3.6")

prompt_caption   <- paste0("B = base only, S = step-by-step, R = rules, I = Instructions; ",
                           "+1ex / +3ex = one / three examples.\n",
                           "ID = infectious disease.")

category_caption <- paste0(
  "a = long-acting therapy/injectables; b = resistance/mutations; ",
  "c = detectable viral load (virologic failure / low-level viremia despite susceptible virus);\n",
  "d = side effects/toxicity; e = patient preference; f = unclear.")
# ============================================================
# 0. Run registry
# ============================================================
# one row per run; required columns:
#   run_id, suffix ("" or "_en"), results_dir, llm, language (= prompt language),
#   chart_language, run_date

registry_path <- file.path(lore_dir, "run_registry.csv")
run_registry  <- read.csv(registry_path, stringsAsFactors = FALSE)

# --- one-time update: adds run_id, suffix and the English run ---
# only runs while the registry has no run_id column; afterwards the file on
# disk has one row per run and this block is skipped
if (!"run_id" %in% names(run_registry)) {
  stopifnot(nrow(run_registry) == 1)
  run_registry$run_id      <- "run1"
  run_registry$suffix      <- ""
  run_registry$results_dir <- file.path(lore_dir, "runs", "run1")
  
  run2_row <- run_registry
  run2_row$run_id      <- "run2"
  run2_row$suffix      <- "_en"
  run2_row$results_dir <- file.path(lore_dir, "runs", "run2")
  run2_row$language    <- "english"   # prompt language; llm and chart_language stay the same
  run2_row$run_date    <- NA          # fill in the date of the English run
  
  run_registry <- rbind(run_registry, run2_row)
  write.csv(run_registry, registry_path, row.names = FALSE)
}

# --- one-time update: adds run3 (new model, German prompts) ---
# copies run1's row (same prompt language) and changes the model;
# skipped once run3 is in the file
if (!"run3" %in% run_registry$run_id) {
  if (run3_llm == "qwen3.6") stop("Set run3_llm at the top of the script before adding run3")
  run3_row <- run_registry[run_registry$run_id == "run1", ]
  run3_row$run_id      <- "run3"
  run3_row$suffix      <- ""
  run3_row$results_dir <- file.path(lore_dir, "runs", "run3")
  run3_row$llm         <- run3_llm
  run3_row$run_date    <- NA          # fill in the date of run3
  if ("runtimes_dir" %in% names(run3_row)) run3_row$runtimes_dir <- NA
  
  run_registry <- rbind(run_registry, run3_row)
  write.csv(run_registry, registry_path, row.names = FALSE)
}

run_registry$suffix[is.na(run_registry$suffix)] <- ""
stopifnot(all(c("run_id", "suffix", "results_dir", "llm", "language") %in% names(run_registry)))
stopifnot(!any(duplicated(run_registry$run_id)))

# where each run's runtime logs are. run1 and run2 share runs/runtimes
# (told apart by the "_en" suffix); every other run has its own folder,
# by default <results_dir>/runtimes. You can override this by adding a
# runtimes_dir column to run_registry.csv.
if (!"runtimes_dir" %in% names(run_registry)) run_registry$runtimes_dir <- NA
no_rt_dir <- is.na(run_registry$runtimes_dir) | run_registry$runtimes_dir == ""
run_registry$runtimes_dir[no_rt_dir] <- ifelse(
  run_registry$run_id[no_rt_dir] %in% c("run1", "run2"),
  file.path(lore_dir, "runs", "runtimes"),
  file.path(run_registry$results_dir[no_rt_dir], "runtimes"))

# labels now include the model, since runs differ in model as well as language
# display label, e.g. "Primary Run (gpt-oss:120b, German)"
run_disp_name <- ifelse(run_registry$run_id %in% names(run_names), run_names[run_registry$run_id], run_registry$run_id)
llm_disp      <- ifelse(run_registry$llm %in% names(llm_names), llm_names[run_registry$llm], run_registry$llm)
run_registry$run_label <- paste0(run_disp_name, " (", llm_disp, ", ", tools::toTitleCase(run_registry$language), ")")
print(run_registry)


# ============================================================
# 1. Load all result files, tag with run info, join reference
# ============================================================

other_suffixes <- setdiff(unique(run_registry$suffix), "")

select_run_files <- function(files, sfx) {
  if (sfx == "") {
    if (length(other_suffixes) == 0) return(files)
    files[!grepl(paste0("(", paste(other_suffixes, collapse = "|"), ")\\.csv$"), files)]
  } else {
    files[grepl(paste0(sfx, "\\.csv$"), files)]
  }
}

all_results <- list()

for (r in seq_len(nrow(run_registry))) {
  run_info <- run_registry[r, ]
  sfx      <- run_info$suffix
  
  result_files <- list.files(path.expand(run_info$results_dir),
                             pattern = "^results_role.*\\.csv$", full.names = TRUE)
  result_files <- select_run_files(result_files, sfx)
  if (length(result_files) == 0) stop("No result files for ", run_info$run_id, " in ", run_info$results_dir)
  
  for (f in result_files) {
    df <- read.csv(f, stringsAsFactors = FALSE)
    colnames(df) <- tolower(colnames(df))
    
    # strip prefix, extension and language suffix -> same version name in every run
    version <- sub(paste0(sfx, "$"), "", gsub("^results_|\\.csv$", "", basename(f)))
    
    df$run_id         <- run_info$run_id
    df$llm            <- run_info$llm
    df$language       <- run_info$language
    df$chart_language <- run_info$chart_language
    df$run_date       <- run_info$run_date
    df$version        <- version
    df$role           <- sub("_v.*", "", version)
    df$addon          <- sub("^role_\\d+_v", "", version)
    
    all_results[[length(all_results) + 1]] <- df
  }
}

master_raw <- rbindlist(all_results, fill = TRUE)

reference_standard <- fread(file.path(lore_dir, "reference_standard.csv"))

master_results <- merge(master_raw, reference_standard,
                        by.x = "document_id", by.y = "case_id", all.x = TRUE)
# recode categories to the new letters (reference AND model predictions)
master_results[, reference_category := recode_cat(reference_category)]
master_results[, label              := recode_cat(label)]
master_results[, correct := label == reference_category]

# checks
print(master_results[, .N, by = run_id])
if (any(is.na(master_results$reference_category))) {
  warning(sum(is.na(master_results$reference_category)), " result rows have no reference category")
}
stopifnot(!any(duplicated(master_results[, .(run_id, version, document_id)])))

if (save_output) write.csv(master_results, file.path(lore_dir, "master_results.csv"), row.names = FALSE)


# ============================================================
# 2. Helper functions
# ============================================================

# print a plot to the Plots pane and (optionally) save it
show_and_save <- function(p, dir, name, w, h) {
  print(p)
  if (save_output) ggsave(file.path(dir, name), p, width = w, height = h, dpi = 300)
  invisible(p)
}

save_table <- function(x, dir, name) {
  if (save_output) write.csv(x, file.path(dir, name), row.names = FALSE)
  invisible(x)
}

# print a gt table to the Viewer pane and (optionally) save it as png
show_and_save_gt <- function(g, dir, name) {
  print(g)
  if (save_output) gt::gtsave(g, file.path(dir, name))
  invisible(g)
}

clean_addon <- function(x) {
  x <- trimws(gsub("_", " ", x))
  ifelse(x == "0 base", "base", x)
}

add_prompt_features <- function(dt) {
  dt[, addon_clean      := clean_addon(addon)]
  dt[, has_step_by_step := as.integer(grepl("step_by_step", addon))]
  dt[, has_rules        := as.integer(grepl("rules", addon))]
  dt[, has_instructions := as.integer(grepl("Instructions", addon))]
  dt[, example_level := factor(
    fifelse(grepl("example_1_example_2_example_3", addon), "three_examples",
            fifelse(grepl("example_1", addon), "one_example", "no_examples")),
    levels = ex_levels)]
  # add-on abbreviation from the flags, e.g. "SR"; "B" = base only
  dt[, addon_abbr := paste0(fifelse(has_step_by_step == 1, "S", ""),
                            fifelse(has_rules == 1, "R", ""),
                            fifelse(has_instructions == 1, "I", ""))]
  dt[addon_abbr == "", addon_abbr := "B"]
  dt[, addon_abbr := factor(addon_abbr, levels = addon_levels)]
  dt[, example_group := factor(unname(example_labels[as.character(example_level)]),
                               levels = unname(example_labels))]
  # add-ons + examples, e.g. "SR +1ex" (for tables within one role)
  dt[, addon_ex_abbr := paste0(addon_abbr, unname(example_suffix[as.character(example_level)]))]
  # whole prompt version, e.g. "Data Abstractor Role: SR +1ex" (for rankings across roles)
  dt[, prompt_abbr := paste0(role_lab(role), ": ", addon_ex_abbr)]
  dt
}

# per-class precision / recall / F1
# (predictions like "invalid_json" count as misses for recall)
compute_class_metrics <- function(ref, pred) {
  keep <- !is.na(ref)
  ref <- ref[keep]; pred <- pred[keep]
  lv  <- sort(unique(c(ref, pred)))
  tab <- table(factor(ref, levels = lv), factor(pred, levels = lv))
  classes <- sort(unique(ref))
  
  tp        <- sapply(classes, function(cls) tab[cls, cls])
  pred_pos  <- colSums(tab)[classes]
  act_pos   <- rowSums(tab)[classes]
  precision <- ifelse(pred_pos == 0, NA_real_, tp / pred_pos)
  recall    <- ifelse(act_pos == 0, NA_real_, tp / act_pos)
  f1        <- ifelse(is.na(precision) | is.na(recall) | (precision + recall) == 0,
                      NA_real_, 2 * precision * recall / (precision + recall))
  
  data.table(class = classes, support = as.integer(act_pos),
             precision = unname(precision), recall = unname(recall), f1 = unname(f1))
}

confusion_df <- function(ref, pred) {
  cc <- as.data.frame(table(reference = ref, predicted = pred))
  cc$row_total <- ave(cc$Freq, cc$reference, FUN = sum)
  cc$pct <- ifelse(cc$row_total > 0, cc$Freq / cc$row_total, NA)
  cc
}

# average value with vs without each prompt component; examples vs no examples;
# optionally roles vs role_0
component_effects <- function(st, value_col, include_roles = FALSE) {
  v <- st[[value_col]]
  out <- rbindlist(lapply(c("step_by_step", "rules", "Instructions"), function(comp) {
    has <- grepl(comp, st$addon)
    data.table(component = comp,
               avg_with = mean(v[has], na.rm = TRUE),
               avg_without = mean(v[!has], na.rm = TRUE))
  }))
  base_ex <- mean(v[st$example_level == "no_examples"], na.rm = TRUE)
  out <- rbind(out, rbindlist(lapply(c("one_example", "three_examples"), function(l) {
    data.table(component = l, avg_with = mean(v[st$example_level == l], na.rm = TRUE),
               avg_without = base_ex)
  })))
  if (include_roles) {
    base_role <- mean(v[st$role == "role_0"], na.rm = TRUE)
    for (rl in setdiff(sort(unique(st$role)), "role_0")) {
      out <- rbind(out, data.table(component = role_lab(rl),
                                   avg_with = mean(v[st$role == rl], na.rm = TRUE),
                                   avg_without = base_role))
    }
  }
  out[component %in% names(component_labels), component := unname(component_labels[component])]
  out[, effect := avg_with - avg_without]
  out[order(-effect)]
}

clean_terms <- function(x) {
  for (rl in names(role_names)) x <- gsub(paste0("role", rl), role_names[[rl]], x, fixed = TRUE)
  x <- gsub("has_step_by_step", "Step-by-step", x)
  x <- gsub("has_rules", "Rules", x)
  x <- gsub("has_instructions", "Instructions", x)
  x <- gsub("example_levelone_example", "One example", x)
  x <- gsub("example_levelthree_examples", "Three examples", x)
  x
}

# per-case error rate across prompt versions, for one run
get_case_errors <- function(rid) {
  master_results[run_id == rid, .(
    n_versions_tested = .N,
    n_wrong   = sum(!correct, na.rm = TRUE),
    pct_wrong = mean(!correct, na.rm = TRUE) * 100
  ), by = .(document_id, reference_category)][order(-pct_wrong)]
}

# linear regression of accuracy on prompt components, for one run
get_regression <- function(rid) {
  st <- summary_table[run_id == rid]
  model <- lm(accuracy ~ role + has_step_by_step + has_rules + has_instructions + example_level, data = st)
  coefs <- as.data.table(tidy(model, conf.int = TRUE))[term != "(Intercept)"]
  coefs[, term_clean := clean_terms(term)]
  coefs[, p_label := ifelse(p.value < 0.005, "p < 0.005",
                            paste0("p = ", formatC(p.value, digits = 3, format = "f")))]
  list(model = model, coefs = coefs)
}

# mixed-effects logistic regression on ALL case-level outcomes for one run
# (one row per case x prompt version, random intercept per case),
# reported as average marginal effects = change in probability of a correct
# classification, so it reads on the same scale as the linear model.
# Fits are cached, so Part A and Part B don't refit the same run.
mixed_cache <- new.env()

get_mixed_regression <- function(rid) {
  if (!is.null(mixed_cache[[rid]])) return(mixed_cache[[rid]])
  
  case_long <- add_prompt_features(copy(master_results[run_id == rid & !is.na(correct)]))
  case_long[, correct := as.integer(correct)]
  
  model <- glmer(
    correct ~ role + has_step_by_step + has_rules + has_instructions + example_level + (1 | document_id),
    data = case_long, family = binomial,
    control = glmerControl(optimizer = "bobyqa")
  )
  
  # discrete 0 -> 1 contrasts for the add-on flags, reference contrasts for factors
  ame <- avg_comparisons(model, variables = list(
    role             = "reference",
    has_step_by_step = c(0, 1),
    has_rules        = c(0, 1),
    has_instructions = c(0, 1),
    example_level    = "reference"
  ))
  
  coefs <- as.data.table(ame)
  coefs[, term_clean := fcase(
    term == "role",          role_lab(paste0("role_", sub(".*?role_(\\d+).*", "\\1", contrast, perl = TRUE))),
    term == "example_level", fifelse(grepl("three_examples", contrast), "Three examples", "One example"),
    default = clean_terms(term)
  )]
  coefs[, p_label := ifelse(p.value < 0.005, "p < 0.005",
                            paste0("p = ", formatC(p.value, digits = 3, format = "f")))]
  
  out <- list(model = model, coefs = coefs,
              n_obs = nrow(case_long),
              n_cases = uniqueN(case_long$document_id),
              n_versions = uniqueN(case_long$version))
  assign(rid, out, envir = mixed_cache)
  out
}

make_metrics_gt <- function(tbl, title) {
  tbl <- as.data.frame(tbl)
  metric_cols <- intersect(c("accuracy", "precision", "recall", "f1"), names(tbl))
  tbl[metric_cols] <- lapply(tbl[metric_cols], round, 3)
  col_labels <- list(role = "Role", addon_clean = "Add-on Combination", addon_ex_abbr = "Prompt",
                     prompt_abbr = "Prompt", accuracy = "Accuracy",
                     precision = "Precision", recall = "Recall", f1 = "F1 Score")
  g <- gt::gt(tbl)
  g <- gt::tab_header(g, title = title)
  g <- gt::cols_label(g, .list = col_labels[intersect(names(col_labels), names(tbl))])
  g <- gt::fmt_percent(g, columns = metric_cols, decimals = 1)
  g <- gt::data_color(g, columns = metric_cols,
                      colors = scales::col_numeric(palette = c("skyblue", "magenta"),
                                                   domain = metric_limits))
  g <- gt::tab_source_note(g, prompt_caption)
  gt::tab_options(g, table.font.size = gt::px(12), heading.title.font.size = gt::px(16))
}

centered_titles <- theme(plot.title = element_text(face = "bold", hjust = 0.5),
                         plot.subtitle = element_text(hjust = 0.5))
caption_theme <- theme(plot.caption = element_text(hjust = 0, size = 12, color = "grey30"))
strip_theme   <- theme(strip.background = element_rect(fill = "grey30", color = NA),
                       strip.text = element_text(color = "white", face = "bold", size = 11),
                       panel.spacing = unit(0.4, "lines"))

# role_lab() is defined at the top (display names)

# ============================================================
# 3. Summary, metrics and runtime tables (all runs)
# ============================================================

# ---- 3a. summary table ----
summary_table <- master_results[, .(
  n_cases   = .N,
  n_correct = sum(correct, na.rm = TRUE),
  n_invalid = sum(label == "invalid_json", na.rm = TRUE),
  accuracy  = mean(correct, na.rm = TRUE)
), by = .(run_id, llm, language, role, addon, version)]
add_prompt_features(summary_table)

# ---- 3b. runtimes ----
# read each run's runtime logs from its own runtimes_dir, keep only the
# prompt files with that run's suffix, strip the suffix -> version name
runtimes <- rbindlist(lapply(seq_len(nrow(run_registry)), function(r) {
  info <- run_registry[r, ]
  sfx  <- info$suffix
  rt_files <- list.files(path.expand(info$runtimes_dir), pattern = "\\.csv$", full.names = TRUE)
  if (length(rt_files) == 0) {
    message("No runtime logs for ", info$run_id, " in ", info$runtimes_dir)
    return(NULL)
  }
  rt <- rbindlist(lapply(rt_files, function(f) {
    x <- read.csv(f, stringsAsFactors = FALSE)
    x <- x[, c("prompt_file", "num_documents", "elapsed_seconds")]
    x$runtime_source <- basename(f)
    x
  }))
  rt[, stem := sub("\\.pdf$", "", prompt_file)]
  if (sfx == "") {
    if (length(other_suffixes) > 0) {
      rt <- rt[!grepl(paste0("(", paste(other_suffixes, collapse = "|"), ")$"), stem)]
    }
    rt[, version := stem]
  } else {
    rt <- rt[grepl(paste0(sfx, "$"), stem)]
    rt[, version := sub(paste0(sfx, "$"), "", stem)]
  }
  rt[, run_id := info$run_id]
  rt
}))

# keep the latest log per version (date from filename, then same-day number)
src_stem <- sub("\\.csv$", "", runtimes$runtime_source)
runtimes[, log_date := as.Date(sub("^runtimes_(\\d{6}).*", "\\1", src_stem), format = "%d%m%y")]
seq_part <- gsub("\\D", "", sub("^runtimes_\\d{6}", "", src_stem))
runtimes[, log_seq := fifelse(seq_part == "", 0L, suppressWarnings(as.integer(seq_part)))]
setorder(runtimes, run_id, version, log_date, log_seq)
runtimes <- runtimes[, .SD[.N], by = .(run_id, version)]

# ---- 3c. merge and check ----
summary_table <- merge(summary_table,
                       runtimes[, .(run_id, version, elapsed_seconds, num_documents)],
                       by = c("run_id", "version"), all.x = TRUE)

print(names(summary_table))
print(summary_table[, .(n_versions = .N, with_runtime = sum(!is.na(elapsed_seconds))), by = run_id])

# ---- 3d. class metrics + metrics table ----
class_metrics <- master_results[, compute_class_metrics(reference_category, label),
                                by = .(run_id, version)]

metrics_table <- class_metrics[, .(
  precision = mean(precision, na.rm = TRUE),
  recall    = mean(recall, na.rm = TRUE),
  f1        = mean(f1, na.rm = TRUE)
), by = .(run_id, version)]

metrics_table <- merge(metrics_table,
                       summary_table[, .(run_id, version, role, addon, addon_clean, accuracy,
                                         n_invalid, elapsed_seconds, example_level, example_group,
                                         addon_abbr, addon_ex_abbr, prompt_abbr)],
                       by = c("run_id", "version"))

# shared colour scales, so runs are comparable figure-to-figure
acc_limits    <- range(summary_table$accuracy, na.rm = TRUE)
metric_limits <- range(unlist(metrics_table[, .(accuracy, precision, recall, f1)]), na.rm = TRUE)

save_table(summary_table, lore_dir, "summary_table.csv")
save_table(metrics_table, lore_dir, "metrics_table.csv")
save_table(class_metrics, lore_dir, "class_metrics.csv")
 

# ============================================================
# PART A: per-run analysis
# ============================================================
# >>> choose the run here, then run A0 and the steps you want <<<

run_a <- "run1"   # "run1", "run2" or "run3"


# ---- A0. setup for the chosen run ----
stopifnot(run_a %in% run_registry$run_id)
fig_dir_a <- file.path(figures_dir, run_a)
tab_dir_a <- file.path(tables_dir, run_a)
dir.create(fig_dir_a, recursive = TRUE, showWarnings = FALSE)
dir.create(tab_dir_a, recursive = TRUE, showWarnings = FALSE)

lab <- run_registry$run_label[run_registry$run_id == run_a]
mr  <- master_results[run_id == run_a]
st  <- summary_table[run_id == run_a][order(-accuracy)]
mt  <- metrics_table[run_id == run_a][order(-accuracy)]

save_table(st, tab_dir_a, "summary_table.csv")
save_table(mt, tab_dir_a, "metrics_table.csv")
message("Part A is now set to: ", lab)

if (!exists("plots")) plots <- list()

sum(!is.na(st$elapsed_seconds))

# ---- A1. are the same cases always wrong? ----
case_errors <- get_case_errors(run_a)
save_table(case_errors, tab_dir_a, "case_error_summary.csv")
save_table(case_errors[pct_wrong >= 80], tab_dir_a, "mostly_wrong.csv")
message(run_a, ": ", sum(case_errors$pct_wrong == 100), " cases wrong in every prompt version")
print(case_errors[pct_wrong >= 80])

p_error_hist <- ggplot(case_errors, aes(x = pct_wrong, fill = after_stat(count))) +
  geom_histogram(bins = 10, color = "white", linewidth = 0.2) +
  scale_fill_gradient(low = "skyblue", high = "magenta", name = "Count") +
  labs(title = "Distribution of per-case error rate across prompt versions", subtitle = lab,
       x = "% of prompt versions that got this case wrong", y = "Number of cases") +
  theme_minimal(base_size = 15) + centered_titles
show_and_save(p_error_hist, fig_dir_a, "error_rate_distribution.png", 10, 6)


# ---- A2. accuracy heatmap ----
p_heatmap <- ggplot(st, aes(x = addon_abbr, y = role, fill = accuracy)) +
  geom_tile(color = "white", linewidth = 0.3) +
  geom_text(aes(label = percent(accuracy, accuracy = 1)), size = 5, color = "grey20") +
  facet_grid(~ example_group, scales = "free_x", space = "free_x") +
  scale_y_discrete(labels = role_lab) +
  scale_fill_gradient(low = "cyan", high = "magenta", limits = acc_limits,
                      labels = percent, name = "Accuracy") +
  labs(title = "Classification Accuracy by Prompt Role and Add-on Combination", subtitle = lab,
       x = "Prompt Add-on Combination", y = "Role", caption = prompt_caption) +
  theme_minimal(base_size = 15) +
  theme(axis.text.x = element_text(size = 12), panel.grid = element_blank()) +
  strip_theme + caption_theme + centered_titles
show_and_save(p_heatmap, fig_dir_a, "heatmap_accuracy.png", 13, 6)
plots[[run_a]]$heatmap      <- p_heatmap         # end of A2

# ---- A3. top 20 prompts ----
top20 <- head(st[, .(prompt_abbr, version, accuracy)], 20)
print(top20)
save_table(top20, tab_dir_a, "top20_prompts.csv")
top10 <- head(st[, .(prompt_abbr, version, accuracy)], 10)
print(top10)
save_table(top10, tab_dir_a, "top10_prompts.csv")
bottom10 <- head(st[order(accuracy), .(prompt_abbr, version, accuracy)], 10)
print(bottom10)
save_table(bottom10, tab_dir_a, "bottom10_prompts.csv")


top10_versions <- c("role_1_v_Instructions", "role_2_v_Instructions_example_1",
                    "role_1_v_rules_Instructions_example_1", "role_1_v_step_by_step_rules_Instructions",
                    "role_2_v_Instructions", "role_2_v_rules_Instructions_example_1_example_2_example_3",
                    "role_2_v_step_by_step_Instructions_example_1", "role_1_v_step_by_step_Instructions_example_1",
                    "role_2_v_step_by_step_Instructions", "role_2_v_step_by_step_rules")

bottom10_versions <- c("role_1_v0_base", "role_3_v_example_1", "role_3_v_step_by_step",
                       "role_0_v_example_1_example_2_example_3", "role_0_v_step_by_step_example_1",
                       "role_1_v_example_1", "role_3_v_step_by_step_example_1_example_2_example_3",
                       "role_3_v0_base", "role_3_v_example_1_example_2_example_3",
                       "role_1_v_example_1_example_2_example_3")

run2_top10 <- summary_table[run_id == "run2" & version %in% top10_versions][order(-accuracy)]
run2_bottom10 <- summary_table[run_id == "run2" & version %in% bottom10_versions][order(accuracy)]

run2_top10
run2_bottom10


# ---- A4. precision / recall / F1 by version, faceted by role ----
metrics_long <- melt(mt[, .(version, role, addon_abbr, example_group, precision, recall, f1)],
                     id.vars = c("version", "role", "addon_abbr", "example_group"),
                     variable.name = "metric", value.name = "value")
p_metrics <- ggplot(metrics_long, aes(x = addon_abbr, y = value, fill = metric)) +
  geom_col(position = "dodge") +
  facet_grid(role ~ example_group, scales = "free_x", space = "free_x",
             labeller = labeller(role = role_lab)) +
  scale_y_continuous(labels = percent, limits = c(0, 1)) +
  scale_fill_manual(values = c("precision" = "skyblue", "recall" = "magenta", "f1" = "blue")) +
  labs(title = "Precision, Recall, and F1 by Prompt Version", subtitle = lab,
       x = "Prompt Add-on Combination", y = "Score", fill = "Metric", caption = prompt_caption) +
  theme_minimal(base_size = 10) +
  theme(axis.text.x = element_text(size = 8)) +
  strip_theme + caption_theme + centered_titles
show_and_save(p_metrics, fig_dir_a, "metrics_facet_by_role.png", 11, 9)


# ---- A5. one metrics table per role (+ gt tables in the Viewer) ----
for (rl in sort(unique(mt$role))) {
  tbl <- mt[role == rl][order(-accuracy), .(version, addon_ex_abbr, accuracy, precision, recall, f1)]
  save_table(tbl, tab_dir_a, paste0("metrics_", rl, ".csv"))
  if (has_gt) {
    g <- make_metrics_gt(tbl[, -"version"],
                         paste0("Metrics by Prompt Version \u2014 ", role_lab(rl), " \u2014 ", lab))
    show_and_save_gt(g, fig_dir_a, paste0("metrics_", rl, ".png"))
  } else {
    print(tbl)
  }
}


# ---- A6. top 20 metrics table ----
top20_metrics <- head(mt[, .(prompt_abbr, accuracy, precision, recall, f1)], 20)
save_table(top20_metrics, tab_dir_a, "metrics_top20_overall.csv")
if (has_gt) {
  show_and_save_gt(make_metrics_gt(top20_metrics, paste0("Top 20 Prompt Versions by Accuracy \u2014 ", lab)),
                   fig_dir_a, "metrics_top20_overall.png")
} else {
  print(top20_metrics)
}


# ---- A7. confusion matrix, best version ----
best_version <- st$version[1]
best_label   <- st$prompt_abbr[1]
message(run_a, ": best version = ", best_version, " = ", best_label, " (", percent(st$accuracy[1], accuracy = 0.1), ")")
cm_best <- confusion_df(mr[version == best_version]$reference_category, mr[version == best_version]$label)

p_cm_best <- ggplot(cm_best, aes(x = predicted, y = reference, fill = pct)) +
  geom_tile(color = "white", linewidth = 0.3) +
  geom_text(aes(label = Freq), size = 4.2, fontface = "bold", color = "grey30", vjust = -0.4) +
  geom_text(aes(label = percent(pct, accuracy = 1)), size = 3, color = "grey30", vjust = 1.4) +
  scale_fill_gradient(low = "skyblue", high = "magenta", limits = c(0, 1),
                      labels = percent, name = "% of row") +
  labs(title = paste0("Confusion Matrix (Best Version: ", best_label, ")"), subtitle = lab,
       x = "LLM-Predicted Category", y = "Reference (Physician) Category",
       caption = category_caption) +
  theme_minimal(base_size = 15) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank(),
        legend.title = element_text(margin = ggplot2::margin(b = 15))) +
  caption_theme + centered_titles
show_and_save(p_cm_best, fig_dir_a, "confusion_matrix_best_version.png", 9, 7)


# ---- A8. confusion matrix pooled across all prompt versions ----
mr_clean <- mr[label != "invalid_json"]
cm_all <- confusion_df(mr_clean$reference_category, mr_clean$label)

p_cm_all <- ggplot(cm_all, aes(x = predicted, y = reference, fill = pct)) +
  geom_tile(color = "white", linewidth = 0.3) +
  geom_text(aes(label = percent(pct, accuracy = 0.1)), size = 4, color = "grey30") +
  scale_fill_gradient(low = "skyblue", high = "magenta", limits = c(0, 1),
                      labels = percent, name = "% of row") +
  labs(title = "Confusion Matrix Averaged Across All Prompts", subtitle = lab,
       x = "LLM-Predicted Category", y = "Reference Category (Physician)", caption = category_caption) +
  theme_minimal(base_size = 15) +
  theme(axis.text.x = element_text(hjust = 1), axis.title.x = element_text(vjust = -1),
        panel.grid = element_blank(), legend.title = element_text(margin = ggplot2::margin(b = 15))) +
  centered_titles
show_and_save(p_cm_all, fig_dir_a, "confusion_matrix_averaged.png", 9, 7)
plots[[run_a]]$cm_all       <- p_cm_all

# ---- A9. top and bottom 10 versions ----
top_bottom <- unique(rbind(head(st, 10), tail(st, 10)))
top_bottom[, version_f := factor(prompt_abbr, levels = rev(prompt_abbr))]
p_top_bottom <- ggplot(top_bottom, aes(x = version_f, y = accuracy, fill = accuracy)) +
  geom_col() +
  geom_text(aes(label = percent(accuracy, accuracy = 1)), hjust = -0.1, size = 3) +
  coord_flip() +
  scale_y_continuous(labels = percent, limits = c(0, 1)) +
  scale_fill_gradient(low = "skyblue", high = "magenta", guide = "none") +
  labs(title = "Top and Bottom 10 Performing Prompt Versions", subtitle = lab, x = NULL, y = "Accuracy",
       caption = prompt_caption) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.major.y = element_blank()) + caption_theme + centered_titles
show_and_save(p_top_bottom, fig_dir_a, "top_bottom_10_versions.png", 9, 7)


# ---- A10. marginal component effects on accuracy ----
acc_effects <- component_effects(st, "accuracy")
print(acc_effects)
save_table(acc_effects, tab_dir_a, "component_effects_accuracy.csv")

p_components <- ggplot(acc_effects, aes(x = reorder(component, effect), y = effect, fill = effect > 0)) +
  geom_col() +
  geom_text(aes(label = percent(effect, accuracy = 0.1), hjust = ifelse(effect > 0, -0.1, 1.1)), size = 5) +
  coord_flip() +
  scale_y_continuous(labels = percent, expand = expansion(mult = 0.25)) +
  scale_fill_manual(values = c("TRUE" = "magenta", "FALSE" = "skyblue"), guide = "none") +
  labs(title = "Average Accuracy Change When Each Component Is Added", subtitle = lab,
       x = NULL, y = "Change in Accuracy (with vs. without component)") +
  theme_minimal(base_size = 15) + centered_titles
show_and_save(p_components, fig_dir_a, "component_effects_accuracy.png", 12, 6)



# ---- A11. accuracy by role ----
role_effects <- st[, .(accuracy = mean(accuracy)), by = role][order(-accuracy)]
print(role_effects)
p_roles <- ggplot(role_effects, aes(x = reorder(role, accuracy), y = accuracy, fill = accuracy)) +
  geom_col() +
  geom_text(aes(label = percent(accuracy, accuracy = 1)), hjust = -0.1, size = 5) +
  coord_flip() +
  scale_x_discrete(labels = role_lab) +
  scale_y_continuous(labels = percent, limits = c(0, 1)) +
  scale_fill_gradient(low = "skyblue", high = "magenta", guide = "none") +
  labs(title = "Average Accuracy by Role (Across All Add-on Combinations)", subtitle = lab,
       x = NULL, y = "Average Accuracy") +
  theme_minimal(base_size = 15) + centered_titles
show_and_save(p_roles, fig_dir_a, "role_effects_accuracy.png", 9, 6)


# ---- A12. regression: component effects on accuracy ----
reg_a     <- get_regression(run_a)
coef_data <- reg_a$coefs
print(summary(reg_a$model))
save_table(coef_data, tab_dir_a, "regression_coefficients.csv")

p_coef <- ggplot(coef_data, aes(x = reorder(term_clean, estimate), y = estimate, color = p.value < 0.05)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey10") +
  geom_pointrange(aes(ymin = conf.low, ymax = conf.high), size = 0.6) +
  geom_text(aes(y = conf.high, label = p_label), hjust = -0.1, size = 4, color = "grey30") +
  coord_flip() +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0.05, 0.25))) +
  scale_color_manual(values = c("TRUE" = "magenta", "FALSE" = "skyblue")) +
  labs(title = "Effect of Prompt Components on Classification Accuracy",
       subtitle = paste0("Linear regression coefficients (95% CI), relative to the base prompt \u2014 ", lab),
       x = NULL, y = "Change in Accuracy") +
  theme_minimal(base_size = 15) +
  theme(axis.title.x = element_text(vjust = -1), legend.position = "none") + centered_titles
show_and_save(p_coef, fig_dir_a, "component_effects_regression.png", 9, 7)


# ---- A12b. mixed-effects logistic regression on all case-level outcomes ----
# (can take a minute; result is cached for Part B)
mixed_a <- get_mixed_regression(run_a)

# sanity check: expect 376 cases; 96 versions for run1, 43 for run2
print(c(n_obs = mixed_a$n_obs, n_cases = mixed_a$n_cases, n_versions = mixed_a$n_versions))
print(summary(mixed_a$model))

coef_mixed <- mixed_a$coefs
print(coef_mixed[, .(term_clean, contrast, estimate, conf.low, conf.high, p.value)])
save_table(coef_mixed, tab_dir_a, "regression_coefficients_mixed.csv")

p_coef_mixed <- ggplot(coef_mixed, aes(x = reorder(term_clean, estimate), y = estimate, color = p.value < 0.05)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey10") +
  geom_pointrange(aes(ymin = conf.low, ymax = conf.high), size = 0.6) +
  geom_text(aes(y = conf.high, label = p_label), hjust = -0.1, size = 4, color = "grey30") +
  coord_flip() +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0.05, 0.25))) +
  scale_color_manual(values = c("TRUE" = "magenta", "FALSE" = "skyblue")) +
  labs(title = "Effect of Prompt Components on Classification Accuracy",
       subtitle = paste0("Average marginal effects, mixed-effects logistic regression (95% CI) \u2014 ", lab),
       x = NULL, y = "Change in Probability of Correct Classification") +
  theme_minimal(base_size = 15) +
  theme(axis.title.x = element_text(vjust = -1), legend.position = "none") + centered_titles
show_and_save(p_coef_mixed, fig_dir_a, "component_effects_regression_mixed.png", 9, 7)


# ---- A12c. linear vs mixed model side by side (with p-values) ----
coef_models <- rbind(
  coef_data[,  .(term_clean, estimate, conf.low, conf.high, p.value, model = "Linear (prompt-level accuracy)")],
  coef_mixed[, .(term_clean, estimate, conf.low, conf.high, p.value, model = "Mixed logistic (case-level, AME)")]
)
save_table(coef_models, tab_dir_a, "regression_linear_vs_mixed.csv")

# format p-values: 3 significant digits, with a "<0.001" style cutoff for very small ones
coef_models[, p_label := ifelse(p.value < 0.001, "p<0.001", paste0("p=", formatC(p.value, digits = 2, format = "g")))]

p_models <- ggplot(coef_models, aes(x = reorder(term_clean, estimate), y = estimate, color = model)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey10") +
  geom_pointrange(aes(ymin = conf.low, ymax = conf.high), position = position_dodge(width = 0.5), size = 0.5) +
  geom_text(aes(label = p_label, y = conf.high),
            position = position_dodge(width = 0.5),
            hjust = -0.15, size = 5, show.legend = FALSE) +
  coord_flip() +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0.05, 0.18))) +  # extra right-side room for labels
  scale_color_manual(values = c("skyblue", "magenta"), name = NULL) +
  labs(title = "Prompt Component Effects: Linear vs. Mixed-Effects Model", subtitle = lab,
       x = NULL, y = "Change in Accuracy / Probability Correct") +
  theme_minimal(base_size = 14) + theme(legend.position = "top") + centered_titles
 
 
show_and_save(p_models, fig_dir_a, "regression_linear_vs_mixed.png", 11, 7)
plots[[run_a]]$coef <- p_models

# ---- A12d. interactions between prompt components (run1 only) ----
# Paste directly after A12c, before A13. Needs A0 and A12b (mixed_a).
# Uses the same case-level data and coding as get_mixed_regression(), so the
# main-effects model from A12b is the reference for the likelihood-ratio tests.
# Only meaningful for run1 (full factorial, 96 prompts); run2/run3 use 43-44
# prompts chosen for main effects, which is too few for 24 interaction terms.

if (run_a != "run1") warning("A12d is designed for run1 (full factorial); interpret other runs with caution")

int_data <- add_prompt_features(copy(master_results[run_id == run_a & !is.na(correct)]))
int_data[, correct := as.integer(correct)]
stopifnot(nrow(int_data) == mixed_a$n_obs)   # same rows as the A12b model

int_ctrl <- glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
# main-effects model refitted on int_data (anova needs the same data object);
# identical specification to A12b, so the estimates match mixed_a$model
int_m0 <- glmer(
  correct ~ role + has_step_by_step + has_rules + has_instructions + example_level + (1 | document_id),
  data = int_data, family = binomial, control = int_ctrl)
stopifnot(isTRUE(all.equal(fixef(int_m0), fixef(mixed_a$model), tolerance = 1e-4)))                  # main-effects model from A12b

# A12d-1. global test: any two-way interaction? (24 extra terms)
int_m_all2 <- glmer(
  correct ~ (role + has_step_by_step + has_rules + has_instructions + example_level)^2 + (1 | document_id),
  data = int_data, family = binomial, control = int_ctrl)
int_global <- anova(int_m0, int_m_all2)
print(int_global)

# A12d-2. which interactions? one LRT per term, Holm-corrected
# (refits the model once per term: can take a while)
int_lrt <- as.data.table(drop1(int_m_all2, test = "Chisq"), keep.rownames = "term")[term != "<none>"]
int_lrt[, p_holm := p.adjust(`Pr(Chi)`, method = "holm")]
int_lrt[, term_clean := clean_terms(term)]
print(int_lrt[order(`Pr(Chi)`)])
save_table(int_lrt, tab_dir_a, "interaction_lrt_all_twoway.csv")

# A12d-3. prespecified interactions
#   instructions x examples : do examples hurt less when the procedure is spelled out?
#   instructions x rules    : both encode the decision procedure -> redundancy?
#   instructions x step     : instructions are themselves a step-wise procedure
int_m_pre <- glmer(
  correct ~ role + has_step_by_step + has_rules + has_instructions + example_level +
    has_instructions:example_level + has_instructions:has_rules + has_instructions:has_step_by_step +
    (1 | document_id),
  data = int_data, family = binomial, control = int_ctrl)
print(anova(int_m0, int_m_pre))
int_lrt_pre <- as.data.table(drop1(int_m_pre, test = "Chisq"), keep.rownames = "term")[grepl(":", term)]
print(int_lrt_pre)
save_table(int_lrt_pre, tab_dir_a, "interaction_lrt_prespecified.csv")
# A12d-3b. does anything beyond rules x instructions matter among S, R, I?
# addon_abbr (8 levels) = all interactions among step-by-step, rules, instructions
int_m_ri <- glmer(
  correct ~ role + has_step_by_step + has_rules + has_instructions + example_level +
    has_rules:has_instructions + (1 | document_id),
  data = int_data, family = binomial, control = int_ctrl)
int_m_addon <- glmer(
  correct ~ role + addon_abbr + example_level + (1 | document_id),
  data = int_data, family = binomial, control = int_ctrl)
print(anova(int_m_ri, int_m_addon))   # 2 df: step x rules, step x instr, step x rules x instr

int_pred_ri    <- as.data.table(avg_predictions(int_m_ri,    by = "addon_abbr"))
int_pred_addon <- as.data.table(avg_predictions(int_m_addon, by = "addon_abbr"))
int_pred_cmp <- merge(int_pred_ri[, .(addon_abbr, pred_ri = estimate)],
                      int_pred_addon[, .(addon_abbr, pred_addon = estimate)], by = "addon_abbr")
int_pred_cmp[, diff_pp := 100 * (pred_addon - pred_ri)]
print(int_pred_cmp)
# A12d-4. effects in percentage points (same AME approach as A12b)
# effect of instructions at each number of examples
int_ame_instr <- avg_comparisons(int_m_pre, variables = list(has_instructions = c(0, 1)),
                                 by = "example_level")
print(int_ame_instr)
# difference: instruction effect with three vs. no examples
# (newer marginaleffects versions may require hypothesis = ~ ... syntax)
print(avg_comparisons(int_m_pre, variables = list(has_instructions = c(0, 1)),
                      by = "example_level", hypothesis = "b3 - b1 = 0"))
# effect of three examples, with vs. without instructions
int_ame_ex <- avg_comparisons(int_m_pre, variables = list(example_level = c("no_examples", "three_examples")),
                              by = "has_instructions")
print(int_ame_ex)
save_table(rbind(as.data.table(int_ame_instr), as.data.table(int_ame_ex), fill = TRUE),
           tab_dir_a, "interaction_ame_instructions_examples.csv")
# effect of rules, with vs. without instructions
int_ame_rules <- avg_comparisons(int_m_pre, variables = list(has_rules = c(0, 1)),
                                 by = "has_instructions")
print(int_ame_rules)

int_ame_instr_by_rules <- avg_comparisons(int_m_pre, variables = list(has_instructions = c(0, 1)),
                                          by = "has_rules")
print(int_ame_instr_by_rules)

# A12d-5. plot: predicted probability correct, instructions x examples
int_pred <- as.data.table(avg_predictions(int_m_pre, by = c("example_level", "has_instructions")))
int_pred[, example_group := factor(unname(example_labels[as.character(example_level)]),
                                   levels = unname(example_labels))]
int_pred[, instr_lab := factor(has_instructions, levels = c(0, 1),
                               labels = c("Without instructions", "With instructions"))]

p_int_instr_ex <- ggplot(int_pred, aes(x = example_group, y = estimate, color = instr_lab, group = instr_lab)) +
  geom_line(position = position_dodge(width = 0.2), linewidth = 0.8) +
  geom_pointrange(aes(ymin = conf.low, ymax = conf.high), position = position_dodge(width = 0.2), size = 0.6) +
  scale_y_continuous(labels = percent) +
  scale_color_manual(values = c("skyblue", "magenta"), name = NULL) +
  labs(title = "Interaction: Instructions x Worked Examples",
       subtitle = paste0("Predicted probability of correct classification (95% CI) \u2014 ", lab),
       x = NULL, y = "Probability correct") +
  theme_minimal(base_size = 15) + theme(legend.position = "top") + centered_titles
show_and_save(p_int_instr_ex, fig_dir_a, "interaction_instructions_examples.png", 9, 6)

# A12d-6. sensitivity: crossed random effects for case and prompt version
int_m_crossed <- update(int_m_pre, . ~ . + (1 | version))
print(VarCorr(int_m_crossed))                       # size of the prompt-level variance
int_fixef_cmp <- data.table(term = names(fixef(int_m_pre)),
                            case_only = fixef(int_m_pre),
                            case_and_prompt = fixef(int_m_crossed)[names(fixef(int_m_pre))])
int_fixef_cmp[, term_clean := clean_terms(term)]
print(int_fixef_cmp)
save_table(int_fixef_cmp, tab_dir_a, "interaction_crossed_random_effects.csv")

# A12d-7. prompt-level check (one accuracy per prompt version)
int_lm0 <- lm(accuracy ~ role + has_step_by_step + has_rules + has_instructions + example_level, data = st)
int_lm2 <- lm(accuracy ~ (role + has_step_by_step + has_rules + has_instructions + example_level)^2, data = st)
print(anova(int_lm0, int_lm2))

# ---- A13. runtime analyses ----
if (!any(!is.na(st$elapsed_seconds))) {
  message(run_a, ": no runtime data, skipping A13")
} else {
  
  st_rt <- st[!is.na(elapsed_seconds)]   # versions without a runtime log are left out (run2: 1, run3: 10)
  
  # A13a. runtime per version
  runtime_sorted <- st_rt[order(elapsed_seconds)]
  runtime_sorted[, version_f := factor(prompt_abbr, levels = prompt_abbr)]
  p_runtime_bar <- ggplot(runtime_sorted, aes(x = version_f, y = elapsed_seconds / 60)) +
    geom_col(fill = "skyblue") +
    coord_flip() +
    labs(title = "Runtime per Prompt Version", subtitle = lab, x = NULL, y = "Runtime (minutes)",
         caption = prompt_caption) +
    theme_minimal(base_size = 9) +
    theme(axis.text.y = element_text(size = 7)) + caption_theme + centered_titles
  show_and_save(p_runtime_bar, fig_dir_a, "runtime_per_version.png", 8, 10)
  
  # A13b. accuracy vs runtime
  p_tradeoff <- ggplot(st_rt, aes(x = elapsed_seconds / 60, y = accuracy, color = role, fill = role)) +
    stat_ellipse(geom = "polygon", alpha = 0.15, color = NA, show.legend = FALSE) +
    geom_point(size = 2.5) +
    scale_y_continuous(labels = percent) +
    scale_color_manual(values = role_colors, labels = role_lab, name = "Role") +
    scale_fill_manual(values = role_colors, labels = role_lab, name = "Role") +
    labs(title = "Accuracy vs. Runtime by Prompt Version", subtitle = lab,
         x = "Runtime (minutes)", y = "Accuracy") +
    theme_minimal(base_size = 15) + centered_titles
  show_and_save(p_tradeoff, fig_dir_a, "accuracy_vs_runtime_tradeoff.png", 9, 7)
  
  # A13c. runtime change per component
  runtime_effects <- component_effects(st_rt, "elapsed_seconds", include_roles = TRUE)
  setnames(runtime_effects, c("avg_with", "avg_without", "effect"),
           c("avg_seconds_with", "avg_seconds_without", "effect_seconds"))
  print(runtime_effects)
  save_table(runtime_effects, tab_dir_a, "runtime_component_effects.csv")
  
  p_runtime_comp <- ggplot(runtime_effects,
                           aes(x = reorder(component, effect_seconds), y = effect_seconds / 60,
                               fill = effect_seconds > 0)) +
    geom_col(color = "grey40", linewidth = 0.4) +
    geom_text(aes(y = 0, label = paste0(ifelse(effect_seconds > 0, "+", ""), round(effect_seconds / 60, 1), " min"),
                  hjust = ifelse(effect_seconds > 0, 1.1, -0.1)), size = 5, color = "black") +
    coord_flip() +
    scale_fill_manual(values = c("TRUE" = "#FF33CC", "FALSE" = "skyblue"), guide = "none") +
    labs(title = "Average Runtime Change When Each Component Is Added",
         subtitle = paste0("Roles compared against Role 0 baseline \u2014 ", lab),
         x = NULL, y = "Change in Runtime (minutes)") +
    theme_minimal(base_size = 15) + centered_titles
  show_and_save(p_runtime_comp, fig_dir_a, "runtime_component_effects.png", 9, 7)
  plots[[run_a]]$tradeoff     <- p_tradeoff        # A13 (already working)
  plots[[run_a]]$runtime_comp <- p_runtime_comp    # A13 (already working)
}

# ============================================================
# PART B: comparison of two runs
# ============================================================
# independent of run_a: computes everything it needs for both runs itself
# >>> choose the comparison here, then run B0 and the steps you want <<<

comparisons <- list(
  language = c(ref = "run1", cmp = "run2"),   # same model, German vs English prompts
  model    = c(ref = "run1", cmp = "run3")    # same German prompts, old vs new model
)
comparison <- "model"   # "language" or "model"


# ---- B0. setup for the chosen comparison ----
stopifnot(comparison %in% names(comparisons))
ref_run <- comparisons[[comparison]][["ref"]]
cmp_run <- comparisons[[comparison]][["cmp"]]
stopifnot(all(c(ref_run, cmp_run) %in% run_registry$run_id))

cmp_fig <- file.path(figures_dir, paste0("comparison_", comparison))
cmp_tab <- file.path(tables_dir, paste0("comparison_", comparison))
dir.create(cmp_fig, recursive = TRUE, showWarnings = FALSE)
dir.create(cmp_tab, recursive = TRUE, showWarnings = FALSE)

runs       <- c(ref_run, cmp_run)
run_labels <- setNames(run_registry$run_label[match(runs, run_registry$run_id)], runs)
run_colors <- setNames(c("skyblue", "magenta"), runs)
lab_ref <- run_labels[[ref_run]]
lab_cmp <- run_labels[[cmp_run]]
run_fill <- setNames(unname(run_colors), unname(run_labels))


# ---- B1. overall summary per run ----
overall <- metrics_table[run_id %in% runs, .(
  n_versions       = .N,
  mean_accuracy    = mean(accuracy),
  median_accuracy  = median(accuracy),
  min_accuracy     = min(accuracy),
  max_accuracy     = max(accuracy),
  mean_macro_f1    = mean(f1, na.rm = TRUE),
  best_version     = prompt_abbr[which.max(accuracy)],
  total_invalid    = sum(n_invalid),
  mean_runtime_min = mean(elapsed_seconds, na.rm = TRUE) / 60,
  total_runtime_h  = sum(elapsed_seconds, na.rm = TRUE) / 3600
), by = run_id]
overall[, run := run_labels[run_id]]
print(overall)
save_table(overall, cmp_tab, "overall_by_run.csv")

if (has_gt) {
  g <- gt::gt(as.data.frame(overall[, .(run, n_versions, mean_accuracy, median_accuracy, min_accuracy,
                                        max_accuracy, mean_macro_f1, best_version, total_invalid,
                                        mean_runtime_min)]))
  g <- gt::tab_header(g, title = "Run comparison: overall performance")
  g <- gt::fmt_percent(g, columns = c("mean_accuracy", "median_accuracy", "min_accuracy",
                                      "max_accuracy", "mean_macro_f1"), decimals = 1)
  g <- gt::fmt_number(g, columns = "mean_runtime_min", decimals = 1)
  g <- gt::cols_label(g, run = "Run", n_versions = "Versions", mean_accuracy = "Mean acc.",
                      median_accuracy = "Median acc.", min_accuracy = "Min acc.", max_accuracy = "Max acc.",
                      mean_macro_f1 = "Mean macro F1", best_version = "Best version",
                      total_invalid = "Invalid outputs", mean_runtime_min = "Mean runtime (min)")
  show_and_save_gt(g, cmp_fig, "overall_by_run.png")
}


# ---- B2. paired comparison per prompt version (McNemar) ----
wide <- merge(
  metrics_table[run_id == ref_run, .(version, role, addon, addon_clean, addon_abbr, example_group, prompt_abbr,
                                     acc_ref = accuracy, f1_ref = f1, sec_ref = elapsed_seconds)],
  metrics_table[run_id == cmp_run, .(version, acc_cmp = accuracy, f1_cmp = f1, sec_cmp = elapsed_seconds)],
  by = "version")

unmatched <- setdiff(union(metrics_table[run_id == ref_run]$version, metrics_table[run_id == cmp_run]$version),
                     wide$version)
if (length(unmatched) > 0) warning("Versions not present in both runs (left out): ", paste(unmatched, collapse = ", "))

# case-level pairing: same case, same prompt version, two runs
paired_cases <- merge(
  master_results[run_id == ref_run, .(version, document_id, reference_category,
                                      label_ref = label, correct_ref = correct)],
  master_results[run_id == cmp_run, .(version, document_id, label_cmp = label, correct_cmp = correct)],
  by = c("version", "document_id"))

# exact McNemar test per version (binomial test on the discordant cases)
mcnemar <- paired_cases[!is.na(correct_ref) & !is.na(correct_cmp), {
  b <- sum(correct_ref & !correct_cmp)
  c <- sum(!correct_ref & correct_cmp)
  .(n_paired_cases    = .N,
    only_ref_correct  = b,
    only_cmp_correct  = c,
    label_agreement   = mean(label_ref == label_cmp),
    p_mcnemar         = if (b + c > 0) binom.test(c, b + c)$p.value else 1)
}, by = version]

wide <- merge(wide, mcnemar, by = "version")
wide[, `:=`(acc_diff = acc_cmp - acc_ref,
            f1_diff = f1_cmp - f1_ref,
            runtime_diff_min = (sec_cmp - sec_ref) / 60,
            p_holm = p.adjust(p_mcnemar, method = "holm"))]
wide <- wide[order(-acc_diff)]
print(wide[, .(prompt_abbr, version, acc_ref, acc_cmp, acc_diff, label_agreement, p_mcnemar, p_holm)])

# export with run ids in the column names instead of ref/cmp
wide_export <- copy(wide)
new_names <- names(wide_export)
new_names <- gsub("^only_cmp_", paste0("only_", cmp_run, "_"), new_names)
new_names <- gsub("^only_ref_", paste0("only_", ref_run, "_"), new_names)
new_names <- gsub("_ref$", paste0("_", ref_run), new_names)
new_names <- gsub("_cmp$", paste0("_", cmp_run), new_names)
setnames(wide_export, new_names)
save_table(wide_export, cmp_tab, "paired_versions.csv")


# ---- B3. does the run (language or model) change accuracy overall? (versions paired) ----
tt <- t.test(wide$acc_cmp, wide$acc_ref, paired = TRUE)
wt <- wilcox.test(wide$acc_cmp, wide$acc_ref, paired = TRUE, exact = FALSE)

top_k <- min(20, nrow(wide))
diff_stats <- data.table(
  comparison               = paste(lab_cmp, "minus", lab_ref),
  n_versions               = nrow(wide),
  mean_acc_diff            = mean(wide$acc_diff),
  ci95_low                 = tt$conf.int[1],
  ci95_high                = tt$conf.int[2],
  p_paired_t               = tt$p.value,
  p_wilcoxon               = wt$p.value,
  versions_better          = sum(wide$acc_diff > 0),
  versions_worse           = sum(wide$acc_diff < 0),
  versions_equal           = sum(wide$acc_diff == 0),
  sig_better_holm          = sum(wide$p_holm < 0.05 & wide$acc_diff > 0),
  sig_worse_holm           = sum(wide$p_holm < 0.05 & wide$acc_diff < 0),
  mean_label_agreement     = mean(wide$label_agreement),
  spearman_rank_corr       = cor(wide$acc_ref, wide$acc_cmp, method = "spearman"),
  top_k                    = top_k,
  top_k_overlap            = length(intersect(head(wide[order(-acc_ref)]$version, top_k),
                                              head(wide[order(-acc_cmp)]$version, top_k))),
  mean_runtime_diff_min    = mean(wide$runtime_diff_min, na.rm = TRUE)
)
print(t(diff_stats))
save_table(diff_stats, cmp_tab, "run_difference_summary.csv")


# ---- B4. run x prompt component interaction (pooled regression) ----
pooled <- summary_table[run_id %in% runs & version %in% wide$version]
pooled[, run := factor(run_id, levels = runs)]
m_main <- lm(accuracy ~ run + role + has_step_by_step + has_rules + has_instructions + example_level, data = pooled)
m_int  <- lm(accuracy ~ run * (role + has_step_by_step + has_rules + has_instructions + example_level), data = pooled)
print(summary(m_main))
print(anova(m_main, m_int))   # do component effects differ between the two runs?
save_table(as.data.table(tidy(m_int, conf.int = TRUE)), cmp_tab, "regression_run_interaction.csv")


# ---- B5. accuracy run vs run, one point per prompt version ----
lims <- range(c(wide$acc_ref, wide$acc_cmp))
p_scatter <- ggplot(wide, aes(x = acc_ref, y = acc_cmp, color = role)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey40") +
  geom_point(size = 2.5, alpha = 0.85) +
  coord_equal(xlim = lims, ylim = lims) +
  scale_x_continuous(labels = percent) +
  scale_y_continuous(labels = percent) +
  scale_color_manual(values = role_colors, labels = role_lab, name = "Role") +
  labs(title = "Accuracy per Prompt Version: Run vs. Run",
       subtitle = "Points above the line are more accurate in the second run",
       x = paste("Accuracy \u2014", lab_ref), y = paste("Accuracy \u2014", lab_cmp)) +
  theme_minimal(base_size = 15) + centered_titles
show_and_save(p_scatter, cmp_fig, "accuracy_scatter_run_vs_run.png", 8, 8)


# ---- B6. dumbbell plot, versions sorted by reference accuracy ----
wide[, version_f := factor(prompt_abbr, levels = prompt_abbr[order(acc_ref)])]
p_dumbbell <- ggplot(wide) +
  geom_segment(aes(x = acc_ref, xend = acc_cmp, y = version_f, yend = version_f), color = "grey60") +
  geom_point(aes(x = acc_ref, y = version_f, color = "ref"), size = 3) +
  geom_point(aes(x = acc_cmp, y = version_f, color = "cmp"), size = 3) +
  scale_color_manual(values = c(ref = "skyblue", cmp = "magenta"), breaks = c("ref", "cmp"),
                     labels = c(lab_ref, lab_cmp), name = NULL) +
  scale_x_continuous(labels = percent) +
  labs(title = "Accuracy per Prompt Version in Both Runs", x = "Accuracy", y = NULL, caption = prompt_caption) +
  theme_minimal(base_size = 11) +
  theme(axis.text.y = element_text(size = 7), legend.position = "top") + caption_theme + centered_titles
show_and_save(p_dumbbell, cmp_fig, "accuracy_dumbbell.png", 9, max(6, nrow(wide) * 0.15))


# ---- B7. heatmap of accuracy differences (* = significant after Holm) ----
diff_lim <- max(abs(wide$acc_diff))
p_diff_heatmap <- ggplot(wide, aes(x = addon_abbr, y = role, fill = acc_diff)) +
  geom_tile(color = "white", linewidth = 0.3) +
  facet_grid(~ example_group, scales = "free_x", space = "free_x") +
  geom_text(aes(label = paste0(ifelse(acc_diff > 0, "+", ""), percent(acc_diff, accuracy = 0.1),
                               ifelse(p_holm < 0.05, "*", ""))), size = 4) +
  scale_y_discrete(labels = role_lab) +
  scale_fill_gradient2(low = "skyblue", mid = "white", high = "magenta", midpoint = 0,
                       limits = c(-diff_lim, diff_lim), labels = percent, name = "Difference") +
  labs(title = "Accuracy Difference by Role and Add-on",
       subtitle = paste0(lab_cmp, " minus ", lab_ref, "  (* p < 0.05, McNemar, Holm-corrected)"),
       x = "Prompt Add-on Combination", y = "Role", caption = prompt_caption) +
  theme_minimal(base_size = 15) +
  theme(axis.text.x = element_text(size = 9), panel.grid = element_blank()) +
  strip_theme + caption_theme + centered_titles
show_and_save(p_diff_heatmap, cmp_fig, "accuracy_difference_heatmap.png", 10, 6)


# ---- B8. distribution of accuracy per run, lines connect the same version ----
acc_long <- rbind(wide[, .(version, run_id = ref_run, accuracy = acc_ref)],
                  wide[, .(version, run_id = cmp_run, accuracy = acc_cmp)])
acc_long[, run := factor(run_labels[run_id], levels = unname(run_labels))]
p_dist <- ggplot(acc_long, aes(x = run, y = accuracy)) +
  geom_line(aes(group = version), color = "grey80") +
  geom_boxplot(aes(fill = run_id), alpha = 0.5, width = 0.35, outlier.shape = NA) +
  geom_point(aes(color = run_id), size = 1.8) +
  scale_fill_manual(values = run_colors, guide = "none") +
  scale_color_manual(values = run_colors, guide = "none") +
  scale_y_continuous(labels = percent) +
  labs(title = "Accuracy Across Prompt Versions by Run",
       subtitle = sprintf("Mean difference %s (95%% CI %s to %s), paired t-test p = %s",
                          percent(diff_stats$mean_acc_diff, accuracy = 0.1),
                          percent(diff_stats$ci95_low, accuracy = 0.1),
                          percent(diff_stats$ci95_high, accuracy = 0.1),
                          formatC(diff_stats$p_paired_t, digits = 3, format = "g")),
       x = NULL, y = "Accuracy") +
  theme_minimal(base_size = 15) + centered_titles
show_and_save(p_dist, cmp_fig, "accuracy_distribution_by_run.png", 8, 7)


# ---- B9. component effects side by side ----
p_comp_cmp <- ggplot(acc_eff_both, aes(x = reorder(component, effect), y = effect, fill = run)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_text(aes(label = paste0(ifelse(effect > 0, "+", ""), percent(effect, accuracy = 0.1)),
                hjust = ifelse(effect > 0, -0.1, 1.1), group = run),
            position = position_dodge(width = 0.8), size = 4) +
  geom_hline(yintercept = 0, color = "grey30") +
  coord_flip() +
  scale_y_continuous(labels = percent, expand = expansion(mult = 0.2)) +
  scale_fill_manual(values = run_fill, name = NULL) +
  labs(title = "Average Accuracy Change per Component, by Run", x = NULL,
       y = "Change in Accuracy (with vs. without component)") +
  theme_minimal(base_size = 15) + theme(legend.position = "top") + centered_titles
show_and_save(p_comp_cmp, cmp_fig, "component_effects_by_run.png", 11, 6)


# ---- B10. regression coefficients side by side ----
coefs_both <- rbindlist(lapply(runs, function(r) cbind(run_id = r, get_regression(r)$coefs)))
coefs_both[, run := factor(run_labels[run_id], levels = unname(run_labels))]

p_coef_cmp <- ggplot(coefs_both, aes(x = reorder(term_clean, estimate), y = estimate, color = run)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey10") +
  geom_pointrange(aes(ymin = conf.low, ymax = conf.high), position = position_dodge(width = 0.5), size = 0.5) +
  coord_flip() +
  scale_y_continuous(labels = percent) +
  scale_color_manual(values = run_fill, name = NULL) +
  labs(title = "Effect of Prompt Components on Accuracy, by Run",
       subtitle = "Linear regression coefficients (95% CI), relative to the base prompt",
       x = NULL, y = "Change in Accuracy") +
  theme_minimal(base_size = 15) + theme(legend.position = "top") + centered_titles
show_and_save(p_coef_cmp, cmp_fig, "component_regression_by_run.png", 10, 7)


# ---- B10b. mixed-effects AMEs side by side (cached fits are reused) ----
mixed_both <- rbindlist(lapply(runs, function(r) {
  cbind(run_id = r, get_mixed_regression(r)$coefs[, .(term_clean, contrast, estimate, conf.low, conf.high, p.value)])
}))
mixed_both[, run := factor(run_labels[run_id], levels = unname(run_labels))]
print(mixed_both)
save_table(mixed_both, cmp_tab, "regression_mixed_by_run.csv")

p_mixed_cmp <- ggplot(mixed_both, aes(x = reorder(term_clean, estimate), y = estimate, color = run)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey10") +
  geom_pointrange(aes(ymin = conf.low, ymax = conf.high), position = position_dodge(width = 0.5), size = 0.5) +
  coord_flip() +
  scale_y_continuous(labels = percent) +
  scale_color_manual(values = run_fill, name = NULL) +
  labs(title = "Effect of Prompt Components on Accuracy, by Run",
       subtitle = "Average marginal effects, mixed-effects logistic regression (95% CI)",
       x = NULL, y = "Change in Probability of Correct Classification") +
  theme_minimal(base_size = 15) + theme(legend.position = "top") + centered_titles
show_and_save(p_mixed_cmp, cmp_fig, "component_regression_mixed_by_run.png", 10, 7)


# ---- B11. per-class F1 (mean over prompt versions) by run ----
class_by_run <- class_metrics[run_id %in% runs & version %in% wide$version, .(
  mean_precision = mean(precision, na.rm = TRUE),
  mean_recall    = mean(recall, na.rm = TRUE),
  mean_f1        = mean(f1, na.rm = TRUE),
  support        = support[1]
), by = .(run_id, class)]
class_by_run[, run := factor(run_labels[run_id], levels = unname(run_labels))]
print(class_by_run)
save_table(class_by_run, cmp_tab, "per_class_metrics_by_run.csv")

p_class <- ggplot(class_by_run, aes(x = class, y = mean_f1, fill = run)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_text(aes(label = percent(mean_f1, accuracy = 1)), position = position_dodge(width = 0.8),
            vjust = -0.4, size = 3.5) +
  scale_y_continuous(labels = percent, limits = c(0, 1.05)) +
  scale_fill_manual(values = run_fill, name = NULL) +
  labs(title = "F1 per Reference Category, by Run", subtitle = "Mean across prompt versions",
       x = "Reference Category", y = "Mean F1") +
  theme_minimal(base_size = 14) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1), legend.position = "top") + centered_titles
show_and_save(p_class, cmp_fig, "per_class_f1_by_run.png", 10, 7)


# ---- B12. pooled confusion matrices side by side ----
cm_both <- rbindlist(lapply(runs, function(r) {
  d <- master_results[run_id == r & version %in% wide$version & label != "invalid_json"]
  cbind(run_id = r, as.data.table(confusion_df(d$reference_category, d$label)))
}))
cm_both[, run := factor(run_labels[run_id], levels = unname(run_labels))]

p_cm_cmp <- ggplot(cm_both, aes(x = predicted, y = reference, fill = pct)) +
  geom_tile(color = "white", linewidth = 0.3) +
  geom_text(aes(label = percent(pct, accuracy = 0.1)), size = 4) +
  facet_wrap(~ run) +
  scale_fill_gradient(low = "skyblue", high = "magenta", limits = c(0, 1), labels = percent, name = "% of row") +
  labs(title = "Confusion Matrices Pooled Across All Prompts, by Run",
       x = "LLM-Predicted Category", y = "Reference Category (Physician)") +
  theme_minimal(base_size = 13) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank()) + centered_titles
show_and_save(p_cm_cmp, cmp_fig, "confusion_matrices_by_run.png", 14, 7)


# ---- B13. are the same cases hard in both runs? ----
case_both <- merge(
  get_case_errors(ref_run)[, .(document_id, reference_category, pct_wrong_ref = pct_wrong)],
  get_case_errors(cmp_run)[, .(document_id, pct_wrong_cmp = pct_wrong)],
  by = "document_id")
case_both[, shift := pct_wrong_cmp - pct_wrong_ref]
save_table(case_both[order(-abs(shift))], cmp_tab, "case_error_rates_by_run.csv")
save_table(case_both[abs(shift) >= 50][order(-abs(shift))], cmp_tab, "cases_shifting_50pp.csv")
print(case_both[abs(shift) >= 50][order(-abs(shift))])

always_wrong_overlap <- data.table(
  always_wrong_ref  = sum(case_both$pct_wrong_ref == 100),
  always_wrong_cmp  = sum(case_both$pct_wrong_cmp == 100),
  always_wrong_both = sum(case_both$pct_wrong_ref == 100 & case_both$pct_wrong_cmp == 100),
  cor_error_rates   = cor(case_both$pct_wrong_ref, case_both$pct_wrong_cmp)
)
print(always_wrong_overlap)
save_table(always_wrong_overlap, cmp_tab, "always_wrong_overlap.csv")

p_case <- ggplot(case_both, aes(x = pct_wrong_ref, y = pct_wrong_cmp, color = reference_category)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey40") +
  geom_jitter(width = 1.2, height = 1.2, alpha = 0.6, size = 2) +
  coord_equal(xlim = c(0, 100), ylim = c(0, 100)) +
  labs(title = "Per-Case Error Rate in Both Runs",
       subtitle = sprintf("%d cases always wrong in both runs; r = %.2f",
                          always_wrong_overlap$always_wrong_both, always_wrong_overlap$cor_error_rates),
       x = paste("% of versions wrong \u2014", lab_ref), y = paste("% of versions wrong \u2014", lab_cmp),
       color = "Reference Category") +
  theme_minimal(base_size = 14) + centered_titles
show_and_save(p_case, cmp_fig, "case_error_rates_run_vs_run.png", 10, 8)
if (!exists("plots")) plots <- list()
plots[[comparison]]$case <- p_case

# ---- B14. runtime comparison ----
if (!(any(!is.na(wide$sec_ref)) && any(!is.na(wide$sec_cmp)))) {
  message("Runtime data missing for one of the runs, skipping B14")
} else {
  
  # B14a. runtime run vs run
  rt_lims <- range(c(wide$sec_ref, wide$sec_cmp) / 60, na.rm = TRUE)
  p_runtime_scatter <- ggplot(wide, aes(x = sec_ref / 60, y = sec_cmp / 60, color = role)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey40") +
    geom_point(size = 2.5) +
    coord_equal(xlim = rt_lims, ylim = rt_lims) +
    scale_color_manual(values = role_colors, labels = role_lab, name = "Role") +
    labs(title = "Runtime per Prompt Version: Run vs. Run",
         subtitle = sprintf("Mean difference %+.1f min per version", diff_stats$mean_runtime_diff_min),
         x = paste("Runtime (min) \u2014", lab_ref), y = paste("Runtime (min) \u2014", lab_cmp)) +
    theme_minimal(base_size = 15) + centered_titles
  show_and_save(p_runtime_scatter, cmp_fig, "runtime_scatter_run_vs_run.png", 8, 8)
  
  # B14b. accuracy vs runtime, both runs
  tradeoff_both <- summary_table[run_id %in% runs & version %in% wide$version]
  tradeoff_both[, run := factor(run_labels[run_id], levels = unname(run_labels))]
  p_tradeoff_cmp <- ggplot(tradeoff_both, aes(x = elapsed_seconds / 60, y = accuracy, color = run, shape = role)) +
    geom_point(size = 2.5, alpha = 0.85) +
    scale_y_continuous(labels = percent) +
    scale_color_manual(values = run_fill, name = "Run") +
    scale_shape_discrete(labels = role_lab) +
    labs(title = "Accuracy vs. Runtime, Both Runs", x = "Runtime (minutes)", y = "Accuracy", shape = "Role") +
    theme_minimal(base_size = 15) + centered_titles
  show_and_save(p_tradeoff_cmp, cmp_fig, "accuracy_vs_runtime_both_runs.png", 10, 7)
}

message("Done.")


# ============================================================
# SECTION C: ALL-RUNS COMPARISON (run1 as baseline)
# Needs sections 0-3 (data + helper functions); independent of Parts A and B
# ============================================================

baseline_run <- "run1"
all_runs     <- c("run1", "run2", "run3")
cmp_runs     <- setdiff(all_runs, baseline_run)   # run2, run3

stopifnot(all(all_runs %in% run_registry$run_id))

all_fig <- file.path(figures_dir, "comparison_all")
all_tab <- file.path(tables_dir, "comparison_all")
dir.create(all_fig, recursive = TRUE, showWarnings = FALSE)
dir.create(all_tab, recursive = TRUE, showWarnings = FALSE)

run_labels_all <- setNames(run_registry$run_label[match(all_runs, run_registry$run_id)], all_runs)
run_colors_all <- setNames(c("skyblue", "magenta", "turquoise"), all_runs)  # extend if >3 runs
run_fill_all   <- setNames(unname(run_colors_all), unname(run_labels_all))


# ---- C1. overall summary per run (now with precision and recall) ----
overall_all <- metrics_table[run_id %in% all_runs, .(
  n_versions        = .N,
  mean_accuracy     = mean(accuracy),
  median_accuracy   = median(accuracy),
  min_accuracy      = min(accuracy),
  max_accuracy      = max(accuracy),
  mean_precision    = mean(precision, na.rm = TRUE),
  mean_recall       = mean(recall, na.rm = TRUE),
  mean_macro_f1     = mean(f1, na.rm = TRUE),
  best_version      = version[which.max(accuracy)],
  total_invalid     = sum(n_invalid),
  mean_runtime_min  = mean(elapsed_seconds, na.rm = TRUE) / 60
), by = run_id]
overall_all[, run := run_labels_all[run_id]]
setcolorder(overall_all, "run")
overall_all[, run_id := NULL]
print(overall_all)
save_table(overall_all, all_tab, "overall_all_runs.csv")

if (has_gt) {
  g <- gt::gt(as.data.frame(overall_all[, .(run, n_versions, mean_accuracy, median_accuracy, min_accuracy,
                                            max_accuracy, mean_precision, mean_recall, mean_macro_f1,
                                            best_version, total_invalid, mean_runtime_min)]))
  g <- gt::tab_header(g, title = "Run comparison: overall performance")
  g <- gt::fmt_percent(g, columns = c("mean_accuracy", "median_accuracy", "min_accuracy",
                                      "max_accuracy", "mean_precision", "mean_recall",
                                      "mean_macro_f1"), decimals = 1)
  g <- gt::fmt_number(g, columns = "mean_runtime_min", decimals = 1)
  g <- gt::cols_label(g, run = "Run", n_versions = "Versions", mean_accuracy = "Mean acc.",
                      median_accuracy = "Median acc.", min_accuracy = "Min acc.", max_accuracy = "Max acc.",
                      mean_precision = "Mean prec.", mean_recall = "Mean recall",
                      mean_macro_f1 = "Mean macro F1", best_version = "Best version",
                      total_invalid = "Invalid outputs", mean_runtime_min = "Mean runtime (min)")
  show_and_save_gt(g, all_fig, "overall_all_runs.png")
}


# ---- C2. paired diffs: each cmp run vs. baseline, stacked into one table ----
build_wide <- function(ref_run, cmp_run) {
  wide <- merge(
    metrics_table[run_id == ref_run, .(version, role, addon, addon_clean, addon_abbr, example_group, prompt_abbr,
                                       acc_ref = accuracy, f1_ref = f1, sec_ref = elapsed_seconds)],
    metrics_table[run_id == cmp_run, .(version, acc_cmp = accuracy, f1_cmp = f1, sec_cmp = elapsed_seconds)],
    by = "version")
  
  paired_cases <- merge(
    master_results[run_id == ref_run, .(version, document_id, reference_category,
                                        label_ref = label, correct_ref = correct)],
    master_results[run_id == cmp_run, .(version, document_id, label_cmp = label, correct_cmp = correct)],
    by = c("version", "document_id"))
  
  mcnemar <- paired_cases[!is.na(correct_ref) & !is.na(correct_cmp), {
    b <- sum(correct_ref & !correct_cmp)
    c <- sum(!correct_ref & correct_cmp)
    .(n_paired_cases = .N, only_ref_correct = b, only_cmp_correct = c,
      label_agreement = mean(label_ref == label_cmp),
      p_mcnemar = if (b + c > 0) binom.test(c, b + c)$p.value else 1)
  }, by = version]
  
  wide <- merge(wide, mcnemar, by = "version")
  wide[, `:=`(acc_diff = acc_cmp - acc_ref, f1_diff = f1_cmp - f1_ref,
              runtime_diff_min = (sec_cmp - sec_ref) / 60,
              p_holm = p.adjust(p_mcnemar, method = "holm"),
              comparison = cmp_run)]
  wide[order(-acc_diff)]
}

wide_all <- rbindlist(lapply(cmp_runs, function(r) build_wide(baseline_run, r)), fill = TRUE)
print(wide_all[, .(comparison, prompt_abbr, acc_ref, acc_cmp, acc_diff, label_agreement, p_mcnemar, p_holm)])
save_table(wide_all, all_tab, "paired_versions_all.csv")


# ---- C3. summary diff stats per comparison, one row per cmp run ----
diff_stats_all <- rbindlist(lapply(cmp_runs, function(r) {
  w <- wide_all[comparison == r]
  tt <- t.test(w$acc_cmp, w$acc_ref, paired = TRUE)
  wt <- wilcox.test(w$acc_cmp, w$acc_ref, paired = TRUE, exact = FALSE)
  top_k <- min(20, nrow(w))
  data.table(
    comparison            = paste(run_labels_all[[r]], "minus", run_labels_all[[baseline_run]]),
    n_versions            = nrow(w),
    mean_acc_diff         = mean(w$acc_diff),
    ci95_low              = tt$conf.int[1],
    ci95_high             = tt$conf.int[2],
    p_paired_t            = tt$p.value,
    p_wilcoxon            = wt$p.value,
    versions_better       = sum(w$acc_diff > 0),
    versions_worse        = sum(w$acc_diff < 0),
    versions_equal        = sum(w$acc_diff == 0),
    sig_better_holm       = sum(w$p_holm < 0.05 & w$acc_diff > 0),
    sig_worse_holm        = sum(w$p_holm < 0.05 & w$acc_diff < 0),
    mean_label_agreement  = mean(w$label_agreement),
    spearman_rank_corr    = cor(w$acc_ref, w$acc_cmp, method = "spearman"),
    top_k                 = top_k,
    top_k_overlap         = length(intersect(head(w[order(-acc_ref)]$version, top_k),
                                             head(w[order(-acc_cmp)]$version, top_k))),
    mean_runtime_diff_min = mean(w$runtime_diff_min, na.rm = TRUE)
  )
}))
print(diff_stats_all)
save_table(diff_stats_all, all_tab, "run_difference_summary_all.csv")


# ---- C4. three-way regression: does run (3 levels) interact with components? ----
pooled_all <- summary_table[run_id %in% all_runs & version %in% unique(wide_all$version)]
pooled_all[, run := factor(run_id, levels = all_runs)]   # run1 is the reference level
m_main_all <- lm(accuracy ~ run + role + has_step_by_step + has_rules + has_instructions + example_level,
                 data = pooled_all)
m_int_all  <- lm(accuracy ~ run * (role + has_step_by_step + has_rules + has_instructions + example_level),
                 data = pooled_all)
print(summary(m_main_all))
print(anova(m_main_all, m_int_all))
save_table(as.data.table(tidy(m_int_all, conf.int = TRUE)), all_tab, "regression_run_interaction_all.csv")


# ---- C5. component effects, all three runs side by side ----
p_comp_all <- ggplot(acc_eff_all, aes(x = reorder(component, effect), y = effect, fill = run)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_text(aes(label = paste0(ifelse(effect > 0, "+", ""), percent(effect, accuracy = 0.1)),
                hjust = ifelse(effect > 0, -0.1, 1.1), group = run),
            position = position_dodge(width = 0.8), size = 4.5) +
  geom_hline(yintercept = 0, color = "grey30") +
  coord_flip() +
  scale_y_continuous(labels = percent, expand = expansion(mult = 0.2)) +
  scale_fill_manual(values = run_fill_all, name = NULL) +
  labs(title = "Average Accuracy Change per Component, All Runs", x = NULL,
       y = "Change in Accuracy (with vs. without component)") +
  theme_minimal(base_size = 15) + theme(legend.position = "top") + centered_titles
show_and_save(p_comp_all, all_fig, "component_effects_all_runs.png", 11, 7)

# ---- C6. mixed-effects regression coefficients, all three runs ----
mixed_all <- rbindlist(lapply(all_runs, function(r) {
  cbind(run_id = r, get_mixed_regression(r)$coefs[, .(term_clean, contrast, estimate, conf.low, conf.high, p.value)])
}))
mixed_all[, run := factor(run_labels_all[run_id], levels = unname(run_labels_all))]
save_table(mixed_all, all_tab, "regression_mixed_all_runs.csv")

p_mixed_all <- ggplot(mixed_all, aes(x = reorder(term_clean, estimate), y = estimate, color = run)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey10") +
  geom_pointrange(aes(ymin = conf.low, ymax = conf.high), position = position_dodge(width = 0.6), size = 0.5) +
  coord_flip() +
  scale_y_continuous(labels = percent) +
  scale_color_manual(values = run_fill_all, name = NULL) +
  labs(title = "Effect of Prompt Components on Accuracy, All Runs",
       subtitle = "Average marginal effects, mixed-effects logistic regression (95% CI)",
       x = NULL, y = "Change in Probability of Correct Classification") +
  theme_minimal(base_size = 15) + theme(legend.position = "top") + centered_titles
show_and_save(p_mixed_all, all_fig, "component_regression_mixed_all_runs.png", 10, 7)

# ---- C6b. linear regression coefficients, all three runs ----
coefs_all <- rbindlist(lapply(all_runs, function(r) {
  cbind(run_id = r, get_regression(r)$coefs[, .(term_clean, estimate, conf.low, conf.high, p.value)])
}))
coefs_all[, run := factor(run_labels_all[run_id], levels = unname(run_labels_all))]
save_table(coefs_all, all_tab, "regression_linear_all_runs.csv")

p_coef_all <- ggplot(coefs_all, aes(x = reorder(term_clean, estimate), y = estimate, color = run)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey10") +
  geom_pointrange(aes(ymin = conf.low, ymax = conf.high), position = position_dodge(width = 0.6), size = 0.5) +
  coord_flip() +
  scale_y_continuous(labels = percent) +
  scale_color_manual(values = run_fill_all, name = NULL) +
  labs(title = "Effect of Prompt Components on Accuracy, All Runs",
       subtitle = "Linear regression coefficients (95% CI), relative to the base prompt",
       x = NULL, y = "Change in Accuracy") +
  theme_minimal(base_size = 15) + theme(legend.position = "top") + centered_titles
show_and_save(p_coef_all, all_fig, "component_regression_linear_all_runs.png", 10, 7)



# ---- C7. accuracy distribution, all three runs, connecting lines where version present in all ----
acc_long_all <- metrics_table[run_id %in% all_runs & version %in% unique(wide_all$version),
                              .(version, run_id, accuracy)]
acc_long_all[, run := factor(run_labels_all[run_id], levels = unname(run_labels_all))]
p_dist_all <- ggplot(acc_long_all, aes(x = run, y = accuracy)) +
  geom_line(aes(group = version), color = "grey85", alpha = 0.6) +
  geom_boxplot(aes(fill = run_id), alpha = 0.5, width = 0.35, outlier.shape = NA) +
  geom_point(aes(color = run_id), size = 1.6) +
  scale_fill_manual(values = run_colors_all, guide = "none") +
  scale_color_manual(values = run_colors_all, guide = "none") +
  scale_x_discrete(labels = function(x) sub(" \\(", "\n(", x)) +
  scale_y_continuous(labels = percent) +
  labs(title = "Accuracy Across Prompt Versions, All Runs", x = "Run", y = "Accuracy") +
  theme_minimal(base_size = 18) + centered_titles
show_and_save(p_dist_all, all_fig, "accuracy_distribution_all_runs.png", 9, 7)


# ---- C7b. dumbbell plot, all three runs, versions sorted by baseline accuracy ----
db_all <- metrics_table[run_id %in% all_runs & version %in% unique(wide_all$version),
                        .(version, prompt_abbr, run_id, accuracy)]
db_all[, run := factor(run_labels_all[run_id], levels = unname(run_labels_all))]

# order by baseline (run1) accuracy
base_order <- db_all[run_id == baseline_run][order(accuracy)]$prompt_abbr
db_all[, version_f := factor(prompt_abbr, levels = base_order)]

# grey line from lowest to highest accuracy per version
db_range <- db_all[, .(acc_min = min(accuracy), acc_max = max(accuracy)), by = version_f]

p_dumbbell_all <- ggplot() +
  geom_segment(data = db_range, aes(x = acc_min, xend = acc_max, y = version_f, yend = version_f),
               color = "grey60") +
  geom_point(data = db_all, aes(x = accuracy, y = version_f, color = run), size = 3, alpha = 0.9) +
  scale_color_manual(values = run_fill_all, name = NULL) +
  scale_x_continuous(labels = percent) +
  labs(title = "Accuracy per Prompt Version, All Runs",
       subtitle = paste0("Sorted by accuracy in ", run_labels_all[[baseline_run]]),
       x = "Accuracy", y = NULL, caption = prompt_caption) +
  theme_minimal(base_size = 15) +
  theme(axis.text.y = element_text(size = 7), legend.position = "top") + caption_theme + centered_titles
show_and_save(p_dumbbell_all, all_fig, "accuracy_dumbbell_all_runs.png", 9,
              max(6, uniqueN(db_all$version) * 0.15))


# ---- C8. per-class F1, all three runs ----
class_all <- class_metrics[run_id %in% all_runs & version %in% unique(wide_all$version), .(
  mean_precision = mean(precision, na.rm = TRUE),
  mean_recall    = mean(recall, na.rm = TRUE),
  mean_f1        = mean(f1, na.rm = TRUE),
  support        = support[1]
), by = .(run_id, class)]
class_all[, run := factor(run_labels_all[run_id], levels = unname(run_labels_all))]
save_table(class_all, all_tab, "per_class_metrics_all_runs.csv")

p_class_all <- ggplot(class_all, aes(x = class, y = mean_f1, fill = run)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_text(aes(label = percent(mean_f1, accuracy = 1)), position = position_dodge(width = 0.8),
            vjust = -0.4, size = 4) +
  scale_y_continuous(labels = percent, limits = c(0, 1.05)) +
  scale_fill_manual(values = run_fill_all, name = NULL) +
  labs(title = "F1 per Reference Category, All Runs", subtitle = "Mean across matched prompt versions",
       x = "Reference Category", y = "Mean F1") +
  theme_minimal(base_size = 14) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1), legend.position = "top") + centered_titles
show_and_save(p_class_all, all_fig, "per_class_f1_all_runs.png", 10, 7)


# ---- C9. confusion matrices, all three runs faceted ----
# (named cm_runs / p_cm_runs so they don't overwrite cm_all / p_cm_all from A8)
cm_runs <- rbindlist(lapply(all_runs, function(r) {
  d <- master_results[run_id == r & version %in% unique(wide_all$version) & label != "invalid_json"]
  cbind(run_id = r, as.data.table(confusion_df(d$reference_category, d$label)))
}))
cm_runs[, run := factor(run_labels_all[run_id], levels = unname(run_labels_all))]

p_cm_runs <- ggplot(cm_runs, aes(x = predicted, y = reference, fill = pct)) +
  geom_tile(color = "white", linewidth = 0.3) +
  geom_text(aes(label = percent(pct, accuracy = 0.1)), size = 4) +
  facet_wrap(~ run, ncol = 3) +
  scale_fill_gradient(low = "skyblue", high = "magenta", limits = c(0, 1), labels = percent, name = "% of row") +
  labs(title = "Confusion Matrices Pooled Across All Prompts, All Runs",
       x = "LLM-Predicted Category", y = "Reference Category (Physician)") +
  theme_minimal(base_size = 15) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank()) + centered_titles
show_and_save(p_cm_runs, all_fig, "confusion_matrices_all_runs.png", 16, 6)


# ---- C10. runtime, all three runs ----
if (any(!is.na(metrics_table[run_id %in% all_runs]$elapsed_seconds))) {
  rt_runs <- summary_table[run_id %in% all_runs & version %in% unique(wide_all$version)]
  rt_runs[, run := factor(run_labels_all[run_id], levels = unname(run_labels_all))]
  
  p_tradeoff_all <- ggplot(rt_runs, aes(x = elapsed_seconds / 60, y = accuracy, color = run, shape = role)) +
    geom_point(size = 2.5, alpha = 0.85) +
    scale_y_continuous(labels = percent) +
    scale_color_manual(values = run_fill_all, name = "Run") +
    scale_shape_discrete(labels = role_lab) +
    labs(title = "Accuracy vs. Runtime, All Runs", x = "Runtime (minutes)", y = "Accuracy", shape = "Role") +
    theme_minimal(base_size = 18) + centered_titles
  show_and_save(p_tradeoff_all, all_fig, "accuracy_vs_runtime_all_runs.png", 10, 7)
}

message("Section C done. All-runs comparison in ", all_fig, " and ", all_tab, ".")




# ============================================================
# SECTION D: FIGURE BLOCKS
# ============================================================
library(patchwork)   # install.packages("patchwork") if needed

blocks_dir <- file.path(figures_dir, "figure_blocks")
dir.create(blocks_dir, recursive = TRUE, showWarnings = FALSE)

fig1 <- plots$run1$heatmap /
  (plots$run1$coef | plots$run1$cm_all) +
  plot_layout(heights = c(1, 1.2)) +
  plot_annotation(tag_levels = "A") &
  theme(plot.tag = element_text(face = "bold", size = 20))

print(fig1)
if (save_output) ggsave(file.path(figures_dir, "figure_block_1.png"), fig1,
                        width = 22, height = 15, dpi = 300)

fig2 <- (plots$run1$tradeoff | plots$run1$runtime_comp) +
  plot_annotation(tag_levels = "A") &
  theme(plot.tag = element_text(face = "bold", size = 20))

show_and_save(fig2, blocks_dir, "figure_block_2.png", 18, 7)


####side by side of the regessions
# ---- C6c. linear vs mixed model, all runs, as figure block ----
# same component order in both panels (sorted by mean estimate across both models)
term_order <- rbind(coefs_all[, .(term_clean, estimate)], mixed_all[, .(term_clean, estimate)])[
  , .(m = mean(estimate)), by = term_clean][order(m)]$term_clean

# same axis range in both panels, so effect sizes are directly comparable
y_lims <- range(c(coefs_all$conf.low, coefs_all$conf.high, mixed_all$conf.low, mixed_all$conf.high))

make_coef_panel <- function(d, title, y_label) {
  d <- copy(d)[, term_clean := factor(term_clean, levels = term_order)]
  ggplot(d, aes(x = term_clean, y = estimate, color = run)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey10") +
    geom_pointrange(aes(ymin = conf.low, ymax = conf.high), position = position_dodge(width = 0.6), size = 0.4) +
    coord_flip(ylim = y_lims) +
    scale_y_continuous(labels = percent) +
    scale_color_manual(values = run_fill_all, name = NULL) +
    labs(title = title, x = NULL, y = y_label) +
    theme_minimal(base_size = 15) + centered_titles
}

p_lin_panel   <- make_coef_panel(coefs_all, "Linear regression (prompt-level accuracy)", "Change in accuracy")
p_mixed_panel <- make_coef_panel(mixed_all, "Mixed logistic regression (case-level, AME)",
                                 "Change in probability of correct classification")

fig_3 <- (p_lin_panel | p_mixed_panel) +
  plot_layout(guides = "collect") +
  plot_annotation(tag_levels = "A") &
  theme(legend.position = "bottom",
        plot.tag = element_text(face = "bold", size = 20))

show_and_save(fig_3, blocks_dir, "figure_block_3.png", 16, 7)


# ---- Figure 4a: accuracy distribution (C7) + accuracy vs runtime (C10) ----
fig4a <- (p_dist_all | p_tradeoff_all) +
  plot_layout(widths = c(1, 1.3)) +
  plot_annotation(tag_levels = "A") &
  theme(plot.tag = element_text(face = "bold", size = 20))

show_and_save(fig4a, blocks_dir, "figure_block_4a.png", 22.5, 8)


# ---- Figure 4b: dumbbell (C7b) + accuracy vs runtime (C10) ----
# the dumbbell is tall (one row per prompt version), so the runtime plot
# sits at the top right with empty space below it instead of being stretched
fig4b <- (p_dumbbell_all | (p_tradeoff_all / plot_spacer() + plot_layout(heights = c(1, 1)))) +
  plot_layout(widths = c(1, 1.2)) +
  plot_annotation(tag_levels = "A") &
  theme(plot.tag = element_text(face = "bold", size = 20))

show_and_save(fig4b, blocks_dir, "figure_block_4b.png", 18, max(10, uniqueN(db_all$version) * 0.15))

# ---- Figure 5: per-case error rates, language (run1 vs run2) and model (run1 vs run3) ----
fig5 <- (plots$language$case | plots$model$case) +
  plot_layout(guides = "collect") +
  plot_annotation(tag_levels = "A") &
  theme(legend.position = "bottom",
        plot.tag = element_text(face = "bold", size = 20))

show_and_save(fig5, blocks_dir, "figure_block_5.png", 18, 9)

# ============================================================
# SECTION E: SENSITIVITY ANALYSIS - excluding category e (long-acting therapy)
# ============================================================
# Cases with reference category a (long-acting therapy; old letter e) are removed.
# Predictions of "a" for the remaining cases still count as errors.

excl_cat  <- "a"                                   # long-acting therapy (new coding)
excl_lab  <- "Excluding a (long-acting)"
sens_runs <- c("run1", "run2", "run3")
sens_fig  <- file.path(figures_dir, "sensitivity_excl_e")
sens_tab  <- file.path(tables_dir,  "sensitivity_excl_e")
dir.create(sens_fig, recursive = TRUE, showWarnings = FALSE)
dir.create(sens_tab, recursive = TRUE, showWarnings = FALSE)

master_excl <- master_results[reference_category != excl_cat]
message(uniqueN(master_excl$document_id), " cases remain after excluding category ", excl_cat)  # expect 282


# ---- E1. prompt-level accuracy and macro metrics without e ----
summary_excl <- master_excl[, .(
  n_cases   = .N,
  n_correct = sum(correct, na.rm = TRUE),
  n_invalid = sum(label == "invalid_json", na.rm = TRUE),
  accuracy  = mean(correct, na.rm = TRUE)
), by = .(run_id, llm, language, role, addon, version)]
add_prompt_features(summary_excl)

class_excl <- master_excl[, compute_class_metrics(reference_category, label), by = .(run_id, version)]
metrics_excl <- class_excl[, .(precision = mean(precision, na.rm = TRUE),
                               recall    = mean(recall, na.rm = TRUE),
                               f1        = mean(f1, na.rm = TRUE)), by = .(run_id, version)]
metrics_excl <- merge(metrics_excl, summary_excl[, .(run_id, version, prompt_abbr, accuracy, n_invalid)],
                      by = c("run_id", "version"))

summarise_runs <- function(mt, analysis) {
  mt[run_id %in% sens_runs, .(
    analysis       = analysis,
    n_versions     = .N,
    mean_accuracy  = mean(accuracy),
    min_accuracy   = min(accuracy),
    max_accuracy   = max(accuracy),
    mean_precision = mean(precision, na.rm = TRUE),
    mean_recall    = mean(recall, na.rm = TRUE),
    mean_macro_f1  = mean(f1, na.rm = TRUE),
    best_version   = prompt_abbr[which.max(accuracy)]
  ), by = run_id]
}
sens_overall <- rbind(summarise_runs(metrics_table, "All categories"),
                      summarise_runs(metrics_excl,  excl_lab))
setorder(sens_overall, run_id, analysis)
print(sens_overall)
save_table(sens_overall, sens_tab, "overall_full_vs_excl_e.csv")

# does the prompt ranking change? (run1, all 96 versions)
rank_check <- merge(summary_table[run_id == "run1", .(version, prompt_abbr, acc_full = accuracy)],
                    summary_excl[run_id == "run1", .(version, acc_excl = accuracy)], by = "version")
print(cor.test(rank_check$acc_full, rank_check$acc_excl, method = "spearman", exact = FALSE))
print(head(rank_check[order(-acc_excl)], 10))   # top 10 without e


# ---- E2. prompt component effects without e (run1) ----
# linear model, prompt level
lin_excl <- as.data.table(tidy(
  lm(accuracy ~ role + has_step_by_step + has_rules + has_instructions + example_level,
     data = summary_excl[run_id == "run1"]), conf.int = TRUE))[term != "(Intercept)"]
lin_excl[, term_clean := clean_terms(term)]

# mixed model, case level (same specification and AME coding as get_mixed_regression)
fit_mixed_ame <- function(dt) {
  d <- add_prompt_features(copy(dt[!is.na(correct)]))
  d[, correct := as.integer(correct)]
  m <- glmer(correct ~ role + has_step_by_step + has_rules + has_instructions + example_level + (1 | document_id),
             data = d, family = binomial, control = glmerControl(optimizer = "bobyqa"))
  ame <- as.data.table(avg_comparisons(m, variables = list(
    role = "reference", has_step_by_step = c(0, 1), has_rules = c(0, 1),
    has_instructions = c(0, 1), example_level = "reference")))
  ame[, term_clean := fcase(
    term == "role",          role_lab(paste0("role_", sub(".*?role_(\\d+).*", "\\1", contrast, perl = TRUE))),
    term == "example_level", fifelse(grepl("three_examples", contrast), "Three examples", "One example"),
    default = clean_terms(term))]
  ame
}
mixed_excl <- fit_mixed_ame(master_excl[run_id == "run1"])   # takes a minute

sens_coefs <- rbind(
  get_regression("run1")$coefs[, .(term_clean, estimate, conf.low, conf.high, p.value,
                                   model = "Linear (prompt-level)", analysis = "All categories")],
  lin_excl[,  .(term_clean, estimate, conf.low, conf.high, p.value,
                model = "Linear (prompt-level)", analysis = excl_lab)],
  get_mixed_regression("run1")$coefs[, .(term_clean, estimate, conf.low, conf.high, p.value,
                                         model = "Mixed logistic (case-level, AME)", analysis = "All categories")],
  mixed_excl[, .(term_clean, estimate, conf.low, conf.high, p.value,
                 model = "Mixed logistic (case-level, AME)", analysis = excl_lab)]
)
save_table(sens_coefs, sens_tab, "regression_full_vs_excl_e_run1.csv")

p_sens_coefs <- ggplot(sens_coefs, aes(x = reorder(term_clean, estimate), y = estimate, color = analysis)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey10") +
  geom_pointrange(aes(ymin = conf.low, ymax = conf.high), position = position_dodge(width = 0.5), size = 0.4) +
  coord_flip() +
  facet_wrap(~ model) +
  scale_y_continuous(labels = percent) +
  scale_color_manual(values = setNames(c("skyblue", "magenta"), c("All categories", excl_lab)), name = NULL) +
  labs(title = "Prompt Component Effects With and Without Long-Acting Therapy (Category a)",
       subtitle = paste0(run_registry$run_label[run_registry$run_id == "run1"], "; 95% CI"),
       x = NULL, y = "Change in accuracy / probability correct") +
  theme_minimal(base_size = 15) + theme(legend.position = "top") + strip_theme + centered_titles
show_and_save(p_sens_coefs, sens_fig, "regression_full_vs_excl_e_run1.png", 14, 7)


# ---- E3. language and model comparisons without e ----
sens_pairs <- list(language = c("run1", "run2"), model = c("run1", "run3"))
sens_cmp <- rbindlist(lapply(sens_pairs, function(p) {
  w <- merge(summary_excl[run_id == p[1], .(version, acc_ref = accuracy)],
             summary_excl[run_id == p[2], .(version, acc_cmp = accuracy)], by = "version")
  tt <- t.test(w$acc_cmp, w$acc_ref, paired = TRUE)
  data.table(n_versions         = nrow(w),
             mean_acc_diff      = mean(w$acc_cmp - w$acc_ref),
             ci95_low           = tt$conf.int[1],
             ci95_high          = tt$conf.int[2],
             p_paired_t         = tt$p.value,
             spearman_rank_corr = cor(w$acc_ref, w$acc_cmp, method = "spearman"))
}), idcol = "comparison")
print(sens_cmp)
save_table(sens_cmp, sens_tab, "run_differences_excl_e.csv")
# compare with the full-data values in tables/comparison_all/run_difference_summary_all.csv


# ============================================================
# Expert review of the 30 hardest cases (Primary Run, original reference + 3rd reviewer)
# ============================================================


expert30 <- data.table(
  document_id = c("KIB-10000230.pdf", "KIB-2643936.pdf",  "KIB-4158660.pdf",  "KIB-5648181.pdf",
                  "KIB-10216715.pdf", "KIB-5101263.pdf",  "KIB-4857968.pdf",  "KIB-7282036.pdf",
                  "KIB-1619713.pdf",  "KIB-785113.pdf",   "KIB-2564645.pdf",  "KIB-2267268.pdf",
                  "KIB-2458810.pdf",  "KIB-10118462.pdf", "KIB-10469919.pdf", "KIB-11301637.pdf",
                  "KIB-10038556.pdf", "KIB-6581498.pdf",  "KIB-5344859.pdf",  "KIB-11276648.pdf",
                  "KIB-7584954.pdf",  "KIB-7845677.pdf",  "KIB-10289023.pdf", "KIB-10055272.pdf",
                  "KIB-3987450.pdf",  "KIB-6271820.pdf",  "KIB-10251306.pdf", "KIB-11155003.pdf",
                  "KIB-10244969.pdf", "KIB-3096637.pdf"),
  expert1 = c("d", "f", "f", "d", "c", "c", "b", "f", "f", "a",
              "f", "d", "f", "f", "f", "f", "f", "f", "f", "c",
              "f", "f", "f", "c", "f", "d", "b", "d", "c",  "a"), 
  expert2 = c("c", "c", "c", "d", "c", "c", "f", "f", "c", "d",
              "c", "a", "d", "f", "f", "f", "c", "d", "c", "d",
              "f", "f", "c", "f", "f", "d", "b", "c", "f", "a"))

# expert labels above were entered in the OLD coding -> recode to the new letters
expert30[, `:=`(expert1 = recode_cat(expert1), expert2 = recode_cat(expert2))]

r1 <- merge(master_results[run_id == "run1"], expert30, by = "document_id")

llm30 <- r1[, {
  tab <- sort(table(label), decreasing = TRUE)
  .(reference     = reference_category[1],
    expert1       = expert1[1],
    expert2       = expert2[1],
    pct_wrong_ref = round(100 * mean(label != reference_category), 1),
    llm_modal     = names(tab)[1],
    llm_modal_n   = as.integer(tab[1]),
    all_labels    = paste0(names(tab), ":", tab, collapse = ", "))
}, by = document_id]

llm30[, outcome := fcase(
  expert1 != expert2,                              "Experts disagree",
  expert1 == reference,                            "Both confirm reference",
  expert1 == llm_modal,                            "Both confirm LLM label",
  default                                        = "Both choose a third category")]
setorder(llm30, -pct_wrong_ref)
print(llm30)
save_table(llm30, file.path(tables_dir, "run1"), "expert_review_hard30.csv")

print(llm30[, .N, by = outcome][, pct := round(100 * N / sum(N), 1)][])

# each expert separately: agreement with reference, with the LLM, and with each other
print(llm30[, .(expert1_eq_reference = sum(expert1 == reference),
                expert2_eq_reference = sum(expert2 == reference),
                expert1_eq_llm       = sum(expert1 == llm_modal),
                expert2_eq_llm       = sum(expert2 == llm_modal),
                experts_agree        = sum(expert1 == expert2),
                n                    = .N)])
# ============================================================
# Visualisation: expert review of the hardest cases
# ============================================================
# same colour per category as before, under the new letters
category_colors <- c(a = "turquoise", b = "#4B1C35", c = "magenta",
                     d = "skyblue", e = "#F2A900", f = "grey70")
category_names  <- c(a = "a  Long-acting", b = "b  Resistance", c = "c  Viral load",
                     d = "d  Side effects", e = "e  Preference", f = "f  Unclear")

outcome_levels <- c("Both confirm reference", "Both confirm LLM label",
                    "Both choose a third category", "Experts disagree")

# case numbers instead of document IDs (no identifiers in the figure)
llm30[, outcome := factor(outcome, levels = outcome_levels)]
setorder(llm30, outcome, -pct_wrong_ref)
llm30[, case_no := factor(paste0("Case ", .I), levels = rev(paste0("Case ", .I)))]

grid_long <- melt(llm30[, .(case_no, outcome, pct_wrong_ref,
                            Reference = reference, `Expert 1` = expert1,
                            `Expert 2` = expert2, `LLM (most frequent)` = llm_modal)],
                  id.vars = c("case_no", "outcome", "pct_wrong_ref"),
                  variable.name = "source", value.name = "category")

p_expert_grid <- ggplot(grid_long, aes(x = source, y = case_no, fill = category)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = category), color = "white", fontface = "bold", size = 4) +
  facet_grid(outcome ~ ., scales = "free_y", space = "free_y",
             labeller = label_wrap_gen(width = 14)) +
  scale_fill_manual(values = category_colors, labels = category_names, name = NULL, drop = FALSE) +
  scale_x_discrete(position = "top") +
  labs(title = "Expert Review of the Hardest Cases",
       subtitle = paste0("Primary Run; ", nrow(llm30), " cases with the highest error rate across 96 prompt versions"),
       x = NULL, y = NULL) +
  theme_minimal(base_size = 13) +
  theme(panel.grid = element_blank(),
        strip.text.y = element_text(angle = 0, hjust = 0),
        legend.position = "bottom") +
  strip_theme + centered_titles
show_and_save(p_expert_grid, fig_dir_a, "expert_review_grid.png", 9, 15)

# expert 1 vs expert 2
ee <- llm30[, .N, by = .(expert1, expert2)]
ee_full <- CJ(expert1 = letters[1:6], expert2 = letters[1:6])
ee_full <- merge(ee_full, ee, by = c("expert1", "expert2"), all.x = TRUE)[is.na(N), N := 0]

agree_n <- sum(llm30$expert1 == llm30$expert2)
p_expert_agree <- ggplot(ee_full, aes(x = expert2, y = expert1, fill = N)) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_tile(data = ee_full[expert1 == expert2], color = "grey20", fill = NA, linewidth = 0.8) +
  geom_text(aes(label = ifelse(N > 0, N, "")), size = 8, color = "grey20") +
  scale_fill_gradient(low = "white", high = "magenta", name = "Cases") +
  scale_y_discrete(limits = rev) +
  labs(title = "Agreement Between Experts",
       subtitle = sprintf("Same category in %d of %d cases (diagonal)", agree_n, nrow(llm30)),
       x = "Expert 2", y = "Expert 1", caption = category_caption) +
  coord_equal() +
  theme_minimal(base_size = 13) +
  theme(panel.grid = element_blank()) + caption_theme + centered_titles
show_and_save(p_expert_agree, fig_dir_a, "expert_agreement_heatmap.png", 7, 7)

# figure block 4 quadrant analysis
fig_expert <- (p_expert_grid | p_expert_agree) +
  plot_layout(widths = c(1.2, 1)) +
  plot_annotation(tag_levels = "A") &
  theme(plot.tag = element_text(face = "bold", size = 20))
show_and_save(fig_expert, blocks_dir, "figure_block_expert_review.png", 20, 11)

quad <- function(expert) {
  agree_ref <- llm30[[expert]] == llm30$reference
  agree_llm <- llm30[[expert]] == llm30$llm_modal
  tab <- table(reference = factor(agree_ref, c(TRUE, FALSE), c("agrees", "disagrees")),
               llm       = factor(agree_llm, c(TRUE, FALSE), c("agrees", "disagrees")))
  b <- sum(agree_ref & !agree_llm)          # reference only
  c <- sum(!agree_ref & agree_llm)          # LLM only
  list(table = tab,
       ref_only = b, llm_only = c,
       p_exact_mcnemar = if (b + c > 0) binom.test(b, b + c)$p.value else 1)
}
quad("expert1")
quad("expert2")

# ---- Expert vs reference / LLM: 2x2 quadrants per expert ----
quad_long <- rbindlist(lapply(c(expert1 = "Expert 1", expert2 = "Expert 2"), function(lbl) NULL))  # placeholder

quad_long <- rbindlist(lapply(c("expert1", "expert2"), function(ex) {
  agree_ref <- llm30[[ex]] == llm30$reference
  agree_llm <- llm30[[ex]] == llm30$llm_modal
  b <- sum(agree_ref & !agree_llm); c <- sum(!agree_ref & agree_llm)
  p <- if (b + c > 0) binom.test(b, b + c)$p.value else 1
  data.table(
    expert   = ex,
    panel    = sprintf("%s  (reference only %d vs LLM only %d; exact McNemar p = %s)",
                       sub("expert", "Expert ", ex), b, c, formatC(p, digits = 2, format = "f")),
    ref      = c("Agrees", "Agrees", "Disagrees", "Disagrees"),
    llm      = c("Agrees", "Disagrees", "Agrees", "Disagrees"),
    n        = c(sum(agree_ref & agree_llm), b, c, sum(!agree_ref & !agree_llm)),
    quadrant = c("Both", "Reference only", "LLM only", "Neither"))
}))
quad_long[, ref := factor(ref, levels = c("Disagrees", "Agrees"))]
quad_long[, llm := factor(llm, levels = c("Agrees", "Disagrees"))]
quad_long[, quadrant := factor(quadrant, levels = c("Reference only", "LLM only", "Both", "Neither"))]

p_quad <- ggplot(quad_long, aes(x = llm, y = ref, fill = quadrant)) +
  geom_tile(color = "white", linewidth = 1.5) +
  geom_text(aes(label = n), size = 9, fontface = "bold", color = "grey15") +
  geom_text(aes(label = quadrant), size = 3.8, color = "grey25", vjust = 4) +
  facet_wrap(~ panel, ncol = 2, labeller = label_wrap_gen(width = 45)) +
  scale_fill_manual(values = c("Reference only" = "skyblue", "LLM only" = "magenta",
                               "Both" = "grey85", "Neither" = "grey95"),
                    name = NULL, breaks = c("Reference only", "LLM only")) +
  coord_equal() +
  labs(title = "Do the Experts Side With the Reference or the LLM?",
       subtitle = paste0("30 most frequently misclassified cases, Primary Run; ",
                         "the test compares the two coloured (discordant) quadrants"),
       x = "Expert agrees with the LLM's most frequent label",
       y = "Expert agrees with the reference") +
  theme_minimal(base_size = 14) +
  theme(panel.grid = element_blank(), legend.position = "bottom") +
  strip_theme + centered_titles
show_and_save(p_quad, fig_dir_a, "expert_quadrants_mcnemar.png", 13, 6.5)
