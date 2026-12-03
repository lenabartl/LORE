library(readr)
library(data.table)

fup <- read_csv("data/csv_260520/fup.csv")
pat <- read_csv("data/csv_260520/pat.csv")

# lowercase all column names in both
names(fup) <- tolower(names(fup))
names(pat) <- tolower(names(pat))

# convert to data.table, if that's what the rest of your pipeline expects
setDT(fup)
setDT(pat)

# --- step 1: total shcs population ---
# assumes `pat` is your pat-table extract (or tailor-table extract), one row per patient
n_total_shcs <- nrow(pat)
n_total_shcs

# --- step 2: latest follow-up on or after 01.01.2024 ---
# last_fup_date = "last follow-up date", sourced from the fup table (tailor table definition)
# make sure the column is parsed as a date, not character
fup[, fupdate := as.Date(fupdate, format = "%d/%m/%Y")]  # adjust format to match your export


cutoff <- as.Date("2024-01-01")

pat_active <- fup[fupdate >= cutoff]
n_active <- nrow(pat_active)
n_active
length(unique(pat_active$id))


summary(pat_active$clinic)

pat_active_uzh <- pat_active[center == 10]
nrow(pat_active_uzh)
length(unique(pat_active_uzh$id))


unique(pat_active_uzh$clinic)
table(pat_active_uzh$center1, useNA = "always")

pat_active_uzh <- pat_active[clinic == "Zuerich"]
length(unique(pat_active_uzh$id))

labels <- read.csv("~/Desktop/LORE/labels.csv")
mtr<- read.csv("~/Desktop/LORE/LLM Trial Excel files/mtr_joined_LLM_first Pass.csv")
names(mtr) <- tolower(names(mtr))
names(labels) <- tolower(names(labels))

labels <- labels %>%
  mutate(kisim.id = as.numeric(gsub("KIB-|\\.pdf", "", document_id)))

# sanity check: did every document_id parse into a number cleanly?
sum(is.na(labels$kisim.id))
head(labels[c("document_id", "kisim.id")])

class(mtr$kisim.id)      # confirm type
class(labels$kisim.id)   # must match after the mutate above

mtr_step1 <- mtr %>% filter(kisim.id %in% labels$kisim.id)
nrow(mtr_step1)


#remove the last removed case from the patient data set
mtr_step1 <- mtr_step1 %>% filter(kisim.id != 10113356)
nrow(mtr_step1)

sum(is.na(mtr_step1$id))   # confirm it's exactly 1 row before a blanket replace

mtr_step1 <- mtr_step1 %>%
  mutate(id = ifelse(is.na(id), 95486, id))

sum(is.na(mtr_step1$id))   # should now be 0

mtr_step1_ids <- mtr_step1 %>% select(id, gs)

#building the table 1 Values
lab <- read_csv("data/csv_260520/lab.csv")
names(lab) <- tolower(names(lab))

#cd4 counts
cd4_summary <- lab %>%
  dplyr::filter(!is.na(cd4), !is.na(cd4date)) %>%
  dplyr::group_by(id) %>%
  dplyr::summarise(
    cd4_nadir = min(cd4, na.rm = TRUE),
    cd4_now = cd4[which.max(cd4date)],
    cd4_now_date = max(cd4date, na.rm = TRUE)
  )
#rna value
rna_summary <- lab %>%
  dplyr::filter(!is.na(rna), !is.na(cd4date)) %>%
  dplyr::group_by(id) %>%
  dplyr::summarise(
    rna_now = rna[which.max(cd4date)],
    rna_now_date = max(cd4date, na.rm = TRUE)
  )

last_fup <- fup %>%
  dplyr::group_by(id) %>%
  dplyr::summarise(last_fup_date = max(fupdate, na.rm = TRUE))

table_1 <- pat %>%
  left_join(last_fup, by = "id")

table_1 <- table_1 %>%
  mutate(age = year(last_fup_date) - born)
sum(mtr_step1$id %in% table_1$id)

table_1_final <- table_1 %>%
  filter(id %in% mtr_step1$id) %>%
  left_join(mtr_step1 %>% select(id, gs), by = "id")

# --- load modif_art (adjust path/filename to match yours) ---
modif_art <- read_csv("data/csv_260520/modif_art.csv")
names(modif_art) <- tolower(names(modif_art))
names(modif_art)  # confirm: id, moddate, enddate, num_art, treatment, etc.

# --- make sure date columns are actually parsed as dates ---
modif_art <- modif_art %>%
  mutate(
    moddate = as.Date(moddate, format = "%d/%m/%Y"),   # adjust format if needed
    enddate = as.Date(enddate, format = "%d/%m/%Y")
  )

# --- number of ART drugs per patient, as of March 2026 ---
review_date <- as.Date("2026-03-01")   # adjust to the exact date you want, e.g. "2026-03-31"

art_march2026 <- modif_art %>%
  filter(id %in% table_1_final$id) %>%
  filter(moddate <= review_date, is.na(enddate) | enddate >= review_date) %>%
  group_by(id) %>%
  slice_max(moddate, n = 1) %>%
  ungroup() %>%
  select(id, num_art, treatment)

# --- join onto table_1_final ---
table_1_final <- table_1_final %>%
  left_join(art_march2026, by = "id")

# --- checks ---
sum(is.na(table_1_final$num_art))   # patients with no active episode as of March 2026
summary(table_1_final$num_art)
table(table_1_final$num_art, useNA = "always")

range(modif_art$moddate, na.rm = TRUE)   # confirm the export actually covers March 2026
range(modif_art$enddate, na.rm = TRUE)

na_ids <- table_1_final %>% filter(is.na(num_art)) %>% pull(id)
na_ids   # confirm it's the 3 you expect

art_fallback <- modif_art %>%
  filter(id %in% na_ids, moddate <= review_date) %>%
  group_by(id) %>%
  slice_max(moddate, n = 1) %>%
  ungroup() %>%
  select(id, num_art_fallback = num_art, treatment_fallback = treatment, moddate_fallback = moddate)

art_fallback
art_fallback %>% left_join(modif_art %>% select(id, moddate, enddate), by = c("id" = "id", "moddate_fallback" = "moddate"))

table_1_final <- table_1_final %>%
  left_join(art_fallback, by = "id") %>%
  mutate(
    num_art = ifelse(is.na(num_art), num_art_fallback, num_art),
    treatment = ifelse(is.na(treatment), treatment_fallback, treatment)
  ) %>%
  select(-num_art_fallback, -treatment_fallback, -moddate_fallback)

sum(is.na(table_1_final$num_art))   # should now be 0, or fewer than 3 if some had no prior episode at all either

n_switches <- modif_art %>%
  dplyr::filter(id %in% table_1_final$id, moddate <= review_date) %>%
  dplyr::group_by(id) %>%
  dplyr::summarise(n_episodes = n_distinct(moddate)) %>%
  dplyr::mutate(n_switches = n_episodes - 1)   # first episode = starting regimen, not a "switch"

table_1_final <- table_1_final %>%
  left_join(n_switches, by = "id")

sum(is.na(table_1_final$n_switches))   # should be 0 if every patient has at least one modif_art episode
summary(table_1_final$n_switches)
table(table_1_final$n_switches, useNA = "always")

art_duration <- modif_art %>%
  dplyr::filter(id %in% table_1_final$id, moddate <= review_date) %>%
  dplyr::mutate(
    episode_end = if_else(is.na(enddate) | enddate > review_date, review_date, enddate),
    episode_days = as.numeric(episode_end - moddate)
  ) %>%
  dplyr::filter(episode_days >= 0) %>%   # drop any malformed rows where end precedes start
  dplyr::group_by(id) %>%
  dplyr::summarise(years_on_art = sum(episode_days, na.rm = TRUE) / 365.25)

table_1_final <- table_1_final %>%
  left_join(art_duration, by = "id")

sum(is.na(table_1_final$years_on_art))
summary(table_1_final$years_on_art)

tailor <- read_csv("data/csv_260520/tailor.csv")
names(tailor) <- tolower(names(tailor))
names(tailor)  # confirm: id, art_start_date, and whatever else lives here

tailor <- tailor %>%
  mutate(art_start_date = as.Date(art_start_date, format = "%d/%m/%Y"))  # adjust format if needed

table_1_final <- table_1_final %>%
  left_join(tailor %>% select(id, art_start_date), by = "id") %>%
  mutate(years_since_art_start = as.numeric(review_date - art_start_date) / 365.25)

sum(is.na(table_1_final$art_start_date))
summary(table_1_final$years_since_art_start)

table_1_final <- table_1_final %>%
  dplyr::mutate(gap = years_since_art_start - years_on_art)

table_1_final <- table_1_final %>%
  left_join(cd4_summary, by = "id") %>%
  left_join(rna_summary, by = "id")

# different gs: use the reference standard (original labels + 3rd reviewer)
reference_standard <- read.csv("~/Desktop/LORE/reference_standard.csv", stringsAsFactors = FALSE)

# bridge kisim_id -> id via mtr_step1
id_lookup <- mtr_step1 %>% select(id, kisim.id) %>% distinct()

class(id_lookup$kisim.id)   # numeric or character? the conversion below must match

gs_from_labels <- reference_standard %>%
  filter(case_id != "KIB-10113356.pdf") %>%                       # excluded from the LLM pipeline
  mutate(kisim.id = as.numeric(sub("^KIB-(\\d+)\\.pdf$", "\\1", case_id))) %>%   # use as.character() if kisim.id is text
  left_join(id_lookup, by = "kisim.id") %>%
  select(id, kisim.id, label = reference_category)

sum(is.na(gs_from_labels$id))                      # expect 0
gs_from_labels %>% count(id) %>% filter(n > 1)     # same patient twice? (e.g. KIB-10055272 / KIB-10244969)
table(gs_from_labels$label)                        # a 133, b 35, c 89, d 14, e 95, f 10

table_1_final <- table_1_final %>%
  select(-any_of("label")) %>%                     # drop a label column from an earlier run, if present
  inner_join(gs_from_labels %>% select(id, label), by = "id")

nrow(table_1_final)                                # should equal the analysed cohort

# quick check: differences to the gs you had before
table_1_final %>% filter(gs != label) %>% select(id, gs, label)

# quick check: does this match what you already have in gs?
table_1_final %>% filter(gs != label) %>% select(id, gs, label)

table1_summary <- table_1_final %>%
  select(
    id,
    age,
    sex,
    ethnicity,
    years_on_art,
    cd4_now,
    cd4_nadir,
    rna_now,
    num_art,            # proxy for tablets/pills per day — see note below
    n_switches,
    label
  )

nrow(table1_summary)
colSums(is.na(table1_summary))

table1_summary <- table1_summary %>%
  mutate(
    sex = factor(sex, levels = c(1, 2), labels = c("Male", "Female")),
    ethnicity = factor(ethnicity, levels = c(0, 1, 2, 3, 4, 9),
                       labels = c("Other", "White", "Black", "Hispano-American", "Asian", "Unknown")),
    label = factor(label, levels = c("a", "b", "c", "d", "e", "f"),
                labels = c("a: Resistance", "b: Viral load", "c: Side effects",
                           "d: Unclear", "e: Long-acting", "f: Preference"))
  )

library(gtsummary)

table1_gt <- table1_summary %>%
  select(-id) %>%
  tbl_summary(
    by = label,
    type = list(num_art ~ "continuous"),
    label = list(
      age ~ "Age (years)",
      sex ~ "Sex",
      ethnicity ~ "Ethnicity",
      years_on_art ~ "Years on ART (excluding interruptions)",
      cd4_now ~ "CD4 count, current (cells/\u00b5L)",
      cd4_nadir ~ "CD4 count, nadir (cells/\u00b5L)",
      rna_now ~ "HIV RNA, current (copies/mL)",
      num_art ~ "Number of ART drugs",
      n_switches ~ "Number of regimen switches"
    ),
    statistic = list(
      all_continuous() ~ "{median} [{p25}, {p75}]",
      all_categorical() ~ "{n} ({p}%)"
    ),
    digits = all_continuous() ~ 1,
    missing = "ifany",
    missing_text = "Missing"
  ) %>%
  add_overall(col_label = "**Overall**, N = {N}") %>%
  add_n() %>%
  modify_header(label ~ "**Characteristic**") %>%
  bold_labels()

table1_gt


library(flextable)
table1_gt %>% as_flex_table() %>%
  save_as_docx(path = "~/Desktop/LORE/table_1_new_reference.docx")

