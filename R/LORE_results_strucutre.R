# ============================================================
# lore_structure.R
# Copies the raw LLM outputs into runs/run1, run2, run3, builds a manifest
# (one row per run x prompt version, with runtime), builds
# reference_standard.csv and checks case coverage of every result file.
# ============================================================

lore_root     <- "~/Desktop/LORE"                                # project root
source_folder <- file.path(lore_root, "Results_trial_Lore")      # raw outputs, run1 + run2
runtimes_dir  <- file.path(lore_root, "runs", "runtimes")        # runtime logs, run1 + run2

# run 3 (Qwen3.6, German prompts): results are already in runs/run3 (same file names as run1)
rt_source3     <- file.path(lore_root, "runs", "runtimes_run3")  # run3 runtime logs (runtimes_04 ... runtimes_14)

read_runtime_logs <- function(dir) {
  files <- list.files(dir, pattern = "\\.csv$", full.names = TRUE)
  if (length(files) == 0) stop("No runtime logs in ", dir)
  do.call(rbind, lapply(files, function(f) {
    x <- read.csv(f)
    x <- x[, c("prompt_file", "num_documents", "elapsed_seconds")]   # common columns only
    x$runtime_source <- basename(f)
    x
  }))
}


# ============================================================
# Runtime logs for run1 + run2 (shared folder, told apart by "_en")
# ============================================================
rt_all <- read_runtime_logs(runtimes_dir)
rt_all$is_en   <- grepl("_en\\.pdf$", rt_all$prompt_file)
rt_all$version <- sub("(_en)?\\.pdf$", "", rt_all$prompt_file)

# check: which versions were logged more than once (reruns)?
dups <- rt_all[duplicated(rt_all[, c("is_en", "version")]) |
                 duplicated(rt_all[, c("is_en", "version")], fromLast = TRUE), ]
dups[order(dups$version), ]

# keep the latest log per version
# - dated logs:    runtimes_DDMMYY.csv, runtimes_DDMMYY_2.csv, "runtimes_DDMMYY (2).csv"
# - numbered logs: runtimes_01_en.csv ... (run2), ordered by their number
src_stem <- sub("\\.csv$", "", rt_all$runtime_source)
is_dated <- grepl("^runtimes_\\d{6}", src_stem)
is_numbered <- grepl("^runtimes_\\d{1,2}(_en)?$", src_stem)
stopifnot(all(is_dated | is_numbered))   # stops if a log has yet another name format

rt_all$log_date <- as.Date(ifelse(is_dated, sub("^runtimes_(\\d{6}).*", "\\1", src_stem), NA),
                           format = "%d%m%y")
seq_part <- ifelse(is_dated, gsub("\\D", "", sub("^runtimes_\\d{6}", "", src_stem)),
                   gsub("\\D", "", src_stem))
rt_all$log_seq <- ifelse(seq_part == "", 0L, as.integer(seq_part))

# check: is any version in BOTH a dated and a numbered log? then the order matters
both <- intersect(rt_all$version[is_dated & rt_all$is_en], rt_all$version[is_numbered & rt_all$is_en])
both   # ideally character(0)

# numbered logs are treated as newer than dated ones
rt_all$log_group <- ifelse(is_numbered, 1L, 0L)
rt_all <- rt_all[order(rt_all$is_en, rt_all$version, rt_all$log_group,
                       rt_all$log_date, rt_all$log_seq, na.last = TRUE), ]
rt_all <- rt_all[!duplicated(rt_all[, c("is_en", "version")], fromLast = TRUE), ]
stopifnot(!any(duplicated(rt_all[, c("is_en", "version")])))


# ============================================================
# RUN 1 (German prompts, gpt-oss:120b)
# ============================================================
run_folder1 <- file.path(lore_root, "runs", "run1")
dir.create(run_folder1, recursive = TRUE, showWarnings = FALSE)

result_files1 <- list.files(source_folder, pattern = "^results_role.*\\.csv$", full.names = TRUE)
result_files1 <- result_files1[!grepl("_en\\.csv$", result_files1)]   # exclude English files
file.copy(result_files1, file.path(run_folder1, basename(result_files1)), overwrite = TRUE)

result_files1 <- basename(result_files1)
manifest1 <- data.frame(
  run_id      = "run1",
  result_file = result_files1,
  version     = gsub("^results_|\\.csv$", "", result_files1)
)
rt1 <- rt_all[!rt_all$is_en, ]
manifest1 <- merge(manifest1, rt1[, c("version", "num_documents", "elapsed_seconds")],
                   by = "version", all.x = TRUE)


# ============================================================
# RUN 2 (English prompts, same model)
# ============================================================
run_folder2 <- file.path(lore_root, "runs", "run2")
dir.create(run_folder2, recursive = TRUE, showWarnings = FALSE)

result_files2 <- list.files(source_folder, pattern = "^results_role.*_en\\.csv$", full.names = TRUE)
file.copy(result_files2, file.path(run_folder2, basename(result_files2)), overwrite = TRUE)

result_files2 <- basename(result_files2)
manifest2 <- data.frame(
  run_id      = "run2",
  result_file = result_files2,
  version     = gsub("^results_|_en\\.csv$", "", result_files2)   # strip _en so versions match run1
)
rt2 <- rt_all[rt_all$is_en, ]
manifest2 <- merge(manifest2, rt2[, c("version", "num_documents", "elapsed_seconds")],
                   by = "version", all.x = TRUE)


# ============================================================
# RUN 3 (German prompts, Qwen3.6)
# results already in runs/run3, logs in runs/runtimes_run3 -> nothing to copy
# ============================================================
run_folder3 <- file.path(lore_root, "runs", "run3")

result_files3 <- list.files(run_folder3, pattern = "^results_role.*\\.csv$")
if (length(result_files3) == 0) stop("No run3 result files in ", run_folder3)

manifest3 <- data.frame(
  run_id      = "run3",
  result_file = result_files3,
  version     = gsub("^results_|\\.csv$", "", result_files3)
)

rt3 <- read_runtime_logs(rt_source3)
rt3$version <- sub("\\.pdf$", "", rt3$prompt_file)

# reruns in run3: keep the latest log (highest log number, e.g. runtimes_14.csv)
rt3[duplicated(rt3$version) | duplicated(rt3$version, fromLast = TRUE), ]
rt3$log_num <- as.integer(gsub("\\D", "", rt3$runtime_source))
rt3 <- rt3[order(rt3$version, rt3$log_num), ]
rt3 <- rt3[!duplicated(rt3$version, fromLast = TRUE), ]
stopifnot(!any(duplicated(rt3$version)))

# logged but no result file (failed runs) - for information only
setdiff(rt3$version, manifest3$version)

manifest3 <- merge(manifest3, rt3[, c("version", "num_documents", "elapsed_seconds")],
                   by = "version", all.x = TRUE)


# ============================================================
# Combine and save
# ============================================================
manifest <- rbind(manifest1, manifest2, manifest3)
manifest$role  <- sub("_v.*", "", manifest$version)
manifest$addon <- sub("^role_\\d+_v_?", "", manifest$version)
manifest <- manifest[, c("run_id", "version", "result_file", "role", "addon",
                         "num_documents", "elapsed_seconds")]

stopifnot(!any(duplicated(manifest[, c("run_id", "version")])))
table(manifest$run_id)                        # run1 96, run2 44, run3 44
aggregate(is.na(elapsed_seconds) ~ run_id, data = manifest, FUN = sum)   # versions without runtime

write.csv(manifest, file.path(lore_root, "manifest.csv"), row.names = FALSE)


# ============================================================
# STEP 3: Build reference_standard.csv - physician ground truth
# labels.csv = final labels (original reviewers + both adjudication rounds)
# ============================================================
labels <- read.csv(file.path(lore_root, "labels.csv"), stringsAsFactors = FALSE)
colnames(labels) <- tolower(colnames(labels))

reference_standard <- data.frame(
  case_id            = labels$document_id,
  reference_category = labels$label
)
stopifnot(nrow(reference_standard) == 377, !anyDuplicated(reference_standard$case_id))
table(reference_standard$reference_category)   # a 141, b 36, c 85, d 10, e 94, f 11

write.csv(reference_standard, file.path(lore_root, "reference_standard.csv"), row.names = FALSE)

# The reference standard covers the full physician-labelled cohort.
# One eligible case (KIB-10113356.pdf) was intentionally excluded from the
# LLM pipeline, so result files should have one case fewer than this.


# ============================================================
# STEP 4: Check case coverage of each result file against the reference
# ============================================================
id_col <- "document_id"

coverage <- do.call(rbind, lapply(seq_len(nrow(manifest)), function(i) {
  res <- read.csv(file.path(lore_root, "runs", manifest$run_id[i], manifest$result_file[i]))
  if (!id_col %in% names(res)) stop("No column '", id_col, "' in ", manifest$result_file[i],
                                    "\n  columns: ", paste(names(res), collapse = ", "))
  ids <- res[[id_col]]
  data.frame(
    run_id         = manifest$run_id[i],
    version        = manifest$version[i],
    n_cases        = nrow(res),
    n_logged       = manifest$num_documents[i],
    missing_vs_ref = length(setdiff(reference_standard$case_id, ids)),
    extra_vs_ref   = length(setdiff(ids, reference_standard$case_id))
  )
}))

# expected: n_cases == 376, missing_vs_ref = 1 (KIB-10113356.pdf), extra_vs_ref = 0
# (n_logged is NA for versions without a runtime log)
coverage[coverage$n_cases != 376 | coverage$missing_vs_ref != 1 | coverage$extra_vs_ref != 0, ]   # should be empty
table(coverage$run_id)