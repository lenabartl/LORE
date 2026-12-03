# ============================================================
# generate_prompt_variants.R
#
# Build LLM prompts out of reusable components (base + optional
# add-ons like examples, step-by-step instructions, role framing,
# etc.), generate every combination, and render each as a labeled
# PDF so you can eyeball / hand out different prompt versions and
# track which combination performs best.
#
# Requires: rmarkdown + pandoc + a working LaTeX distribution
# (tinytex is the easiest route: install.packages("tinytex");
# tinytex::install_tinytex())
# ============================================================

library(rmarkdown)
library(purrr)
library(stringr)
library(fs)
library(glue)
library(tinytex)
##########german_prompt_generator##########
# ------------------------------------------------------------
# 1. DEFINE YOUR COMPONENTS
# ------------------------------------------------------------
# `base` is always included in every version (this is your prompt_v0).
# Everything else in `optional` is a component that may or may not be
# switched on for a given version. Edit the text below to your own
# prompts — keep each component self-contained so it reads sensibly
# whether it's alone or stacked with others.

base_component <- "
Aufgabe: Klassifiziere, warum der Patient auf einem Multimedikamenten-Regime (MTR) ist, basierend auf der gesamten Patientenakte.
Kategorien (in absteigender Priorität, bei mehreren zutreffenden Gründen gilt die höchste):

e = Long-Acting Therapie / Injectables
a = Resistenz /Mutationen (e.g. Codes wie M184V oder K103)
b = Nachweisbare Viralload: High viral load / virologisches Versagen / low-level viremia, Blips + Add-on-Therapie, aber empfindliches Virus (keine Resistenz)
c = Nebenwirkungen/Toxizität / Vermeidung von Toxizität/Nebenwirkungen zu jedem Zeitpunkt (z.b. auch Schwangerschaft und Stillen)
f = Patientenwunsch (z.b. Zufriedenheit mit der Therapie)
d = unklar (nur wenn keine der obigen Kategorien durch die Akte belegt ist)

Rangfolge (absteigend): e > a > b > c  > f > d
"

roles <- list(
 
  role_0 = ""
  
  ,
  
  role_1 = "
Du bist ein erfahrener Clinical Data Abstractor, spezialisiert auf die
strukturierte Auswertung nach einem festen Klassifikationsschema von Patientenakten im Bereich HIV/Infektiologie.
",
  
  role_2 = "
Du bist eine erfahrene Infektiologin mit Spezialisierung auf
antiretrovirale Therapie (ART) und Multimedikament-Regime bei
HIV-Patient:innen, du analysiert die Akten nach einem festen Klassifikationsschema.
",
  
  role_3 = "
Du bist ein Coding Spezialist, spezialisiert auf die retrospektive
Kategorisierung klinischer Verläufe nach einem festen
Klassifikationsschema.
"
  
)


optional_components <- list(
 
  step_by_step = 
  "Klassifiziere die Patientenakte Schritt für Schritt"

,

rules = "
  Regeln:
- Berücksichtige die gesamte Akte über die Zeit, nicht nur den aktuellen Stand. Ein Grund zählt auch dann, wenn er zu einem früheren Zeitpunkt dokumentiert wurde und aktuell nicht mehr relevant ist.
- Wähle die Kategorie mit der höchsten Priorität gemäß obiger Liste, unabhängig davon, wann sie zeitlich in der Akte auftritt.
- Ignoriere ausschließlich den vorherigen Chatverlauf dieser Konversation (nicht die Historie innerhalb der Patientenakte selbst).
- Nutze Kategorie d (unklar) nur, wenn die Akte keinen der Gründe a, b, c, e, f belegt.
  "
,

Instructions = "
-  Vollständiges Screening: Lies die gesamte Akte chronologisch durch. Identifiziere JEDE Textstelle, die auf einen der Gründe a, b, c, e oder f hinweist — unabhängig davon, ob dieser Grund aktuell noch relevant ist oder nur zu einem früheren Zeitpunkt dokumentiert wurde. 
-  Auflistung der Belegstellen: Erstelle für jede identifizierte Kategorie eine kurze Liste der Belegstellen (Zeitpunkt + Kurzzitat oder Paraphrase aus der Akte), die diese Kategorie stützen. 
-  Kandidatenliste: Fasse zusammen, welche Kategorien (aus a, b, c, e, f) durch mindestens eine Belegstelle in der Akte gestützt sind. 
-  Priorisierung: Wende die Rangfolge e > a > b > c > f > d auf die Kandidatenliste an und bestimme die am höchsten priorisierte zutreffende Kategorie. 
-  Sonderfall d: Falls in Schritt 3 keine Kategorie (a, b, c, e, f) durch die Akte belegt werden konnte, wähle d = unklar."
,

#####EXAMPLES FOR ONE-SHOT and FEW-SHOT############### 

  example_1 = "# BEISPIEL c (Vorbeugung von Nebenwirkungen) 2021: Umstellung von TDF-haltigem Regime auf TAF, obwohl keine manifeste Nephrotoxizität vorliegt 
  – Begründung im Eintrag:prophylaktischer Wechsel bei grenzwertiger eGFR, um renale Toxizität zu vermeiden. 2023–2026: eGFR stabil, keine weiteren Auffälligkeiten,
  Regime unverändert. 
  
  → Korrekte Antwort: c – der Wechsel erfolgte nicht wegen einer bereits eingetretenen Nebenwirkung, 
  sondern zur Vorbeugung; das zählt ebenfalls als c, auch wenn seither nichts Auffälliges mehr dokumentiert ist.

"
,

example_2 = "# BEISPIEL b Nachweisbare Viralload: High viral load / virologisches Versagen / low-level viremia, Blips + Add-on-Therapie, aber empfindliches Virus (keine Resistenz)
  2020: Einzelner Blip (Viruslast kurzzeitig 150 Kopien/ml), 
danach Add-on eines zusätzlichen Wirkstoffs zur Verstärkung des Regimes. Resistenztestung zu diesem Zeitpunkt: keine Mutationen nachweisbar, 
Virus weiterhin empfindlich auf alle Substanzklassen. 2021–2026: durchgehend supprimiert unter dem intensivierten Regime. 

→ Korrekte Antwort: b – ein Blip mit nachfolgender Therapieintensivierung, aber ausdrücklich OHNE nachweisbare Resistenz, 
entspricht per Definition B und nicht A; die Abwesenheit von Resistenzmutationen ist hier der entscheidende Unterschied zur Kategorie A "
,

example_3 = "# BEISPIEL f (Patientenwunsch) 2022: Ärztin schlägt Vereinfachung auf ein modernes Zweifach- bzw. Einzeltabletten-Regime vor, 
medizinisch wäre ein Wechsel unproblematisch möglich. Patient lehnt ab und möchte aus Gewohnheit beim bestehenden, 
seit Jahren eingespielten Multimedikamentenregime bleiben. Dokumentiert: Wechsel medizinisch möglich, Patient wünscht auf eigenen Wunsch Verbleib im aktuellen Regime. 
2023–2026: kein weiterer Wechselversuch, Regime unverändert fortgeführt. 

→ Korrekte Antwort: f – der Patient bleibt auf dem MTR nicht aus medizinischer Notwendigkeit (keine Resistenz, keine Nebenwirkungen, kein Versagen), 
sondern weil er es explizit so wünscht; damit ist der Patientenwunsch der Grund für das Fortbestehen des Multimedikamentenregimes."

  
)

# ------------------------------------------------------------
# 2. CHOOSE WHICH COMBINATIONS TO GENERATE
# ------------------------------------------------------------
# Split optional components into:
#   - free_addons: everything that can be freely combined (normal power set)
#   - the three "example_*" components, which are constrained to only
#     appear as: none / example_1 alone / all three together
#     (never example_2 or example_3 alone, never partial pairs)

example_names <- c("example_1", "example_2", "example_3")
free_addon_names <- setdiff(names(optional_components), example_names)

# Power set of the freely-combinable add-ons
free_addon_combos <- map(0:length(free_addon_names), ~ combn(free_addon_names, .x, simplify = FALSE)) |>
  unlist(recursive = FALSE)

# The three allowed example "modes"
example_modes <- list(
  character(0),                # no examples
  "example_1",                 # example_1 only
  c("example_1", "example_2", "example_3")  # all three
)

# Cross roles x free-addon-combos x example-modes, then merge each
# example mode into the addon list for that combo
combo_list <- cross3(names(roles), free_addon_combos, example_modes) |>
  map(~ list(role = .x[[1]], addons = c(.x[[2]], .x[[3]])))


# ------------------------------------------------------------
# 3. ASSEMBLE PROMPT TEXT FOR A GIVEN COMBINATION
# ------------------------------------------------------------
build_prompt_text <- function(role_name, addon_names) {
  parts <- c(roles[[role_name]], base_component, optional_components[addon_names])
  paste(parts, collapse = "\n")
}

version_label <- function(role_name, addon_names) {
  if (length(addon_names) == 0) return(paste0(role_name, "_v0_base"))
  paste0(role_name, "_v_", paste(addon_names, collapse = "_"))
}

# ------------------------------------------------------------
# 4. RENDER ONE PROMPT VERSION TO PDF
# ------------------------------------------------------------
render_prompt_pdf <- function(role_name, addon_names, out_dir) {
  
  label <- version_label(role_name, addon_names)
  prompt_text <- build_prompt_text(role_name, addon_names)
  
  # Escape any raw LaTeX-special characters that could otherwise break rendering
  # (mainly relevant if your components ever contain %, $, _, #, etc.)
  
  rmd_content <- glue(
    "---\n",
    "output:\n",
    "  pdf_document:\n",
    "    latex_engine: pdflatex\n",
    "header-includes:\n",
    "  - \\pagenumbering{{gobble}}\n",
    "---\n\n",
    "{prompt_text}\n"
  )
  
  tmp_rmd <- file_temp(ext = "Rmd")
  writeLines(rmd_content, tmp_rmd)
  
  dir_create(out_dir)
  out_file <- path(out_dir, paste0(label, ".pdf"))
  
  render(
    input = tmp_rmd,
    output_file = path_file(out_file),
    output_dir = out_dir,
    quiet = TRUE
  )
  
  file_delete(tmp_rmd)
  out_file
}

# ------------------------------------------------------------
# 5. RUN: GENERATE ALL VERSIONS + A MANIFEST TO LOG RESULTS IN
# ------------------------------------------------------------

output_dir <- file.path(Sys.getenv("HOME"), "Desktop", "prompt_variants_pdf")
dir_create(output_dir)

manifest <- map_dfr(combo_list, function(combo) {
  message("Rendering: ", version_label(combo$role, combo$addons))
  pdf_path <- render_prompt_pdf(combo$role, combo$addons, output_dir)
  tibble::tibble(
    version = version_label(combo$role, combo$addons),
    role = combo$role,
    addons = if (length(combo$addons) == 0) "none" else paste(combo$addons, collapse = ", "),
    pdf_path = as.character(pdf_path),
    n_cases_tested = NA_integer_,
    n_correct = NA_integer_,
    accuracy = NA_real_,
    notes = NA_character_
  )
})





write.csv(manifest, path(output_dir, "manifest.csv"), row.names = FALSE)

message(glue("Generated {nrow(manifest)} prompt versions in '{output_dir}/'."))
message("Fill in n_cases_tested / n_correct / accuracy in manifest.csv as you test each version.")

# ------------------------------------------------------------

############creating the subset prompts, for the LLM Runs#####################

install.packages("AlgDesign")
library(AlgDesign)
library(dplyr)

# --- recreate component flags from addon_clean ---
summary_table$has_step_by_step <- as.integer(grepl("step by step", summary_table$addon_clean))
summary_table$has_rules <- as.integer(grepl("rules", summary_table$addon_clean))
summary_table$has_Instructions <- as.integer(grepl("Instructions", summary_table$addon_clean))

candidates <- summary_table %>%
  select(version, role, has_step_by_step, has_rules, has_Instructions, example_level, accuracy)

candidates$role <- factor(candidates$role)
candidates$has_step_by_step <- factor(candidates$has_step_by_step)
candidates$has_rules <- factor(candidates$has_rules)
candidates$has_Instructions <- factor(candidates$has_Instructions)
candidates$example_level <- factor(candidates$example_level)

# identify the top-performing prompt
top_version <- candidates$version[which.max(candidates$accuracy)]
top_version

# reorder so the top performer is row 1 (required by augment logic)
candidates_top <- subset(candidates, version == top_version)
candidates_rest <- subset(candidates, version != top_version)
candidates_reordered <- rbind(candidates_top, candidates_rest)

# force row 1 (the top performer) into the design, optimize the remaining 29 around it
design <- optFederov(~ role + has_step_by_step + has_rules + has_Instructions + example_level,
                     data = candidates_reordered, nTrials = 30,
                     augment = TRUE, rows = 1)

subset_versions <- candidates_reordered$version[design$rows]
subset_versions

# sanity check - confirm top performer made it in
top_version %in% subset_versions

write.csv(data.frame(version = subset_versions), "~/Desktop/LORE/llm_validation_subset.csv", row.names = FALSE)


top20 <- arrange(summary_table, desc(accuracy))
top20 <- head(top20, 20)

overlap <- intersect(subset_versions, top20$version)

length(overlap)      # how many of the 30 D-optimal picks are also in the top 20
overlap               # which ones specifically

bottom10 <- arrange(summary_table, accuracy)
bottom10 <- head(bottom10, 10)

overlap_bottom <- intersect(subset_versions, bottom10$version)

length(overlap_bottom)   # how many of the 30 D-optimal picks are also in the bottom 10
overlap_bottom            # which ones specifically

top10 <- arrange(summary_table, desc(accuracy))
top10 <- head(top10, 10)

bottom10 <- arrange(summary_table, accuracy)
bottom10 <- head(bottom10, 10)

# find which top10/bottom10 versions are NOT already in the D-optimal subset
missing_top10 <- setdiff(top10$version, subset_versions)
missing_bottom10 <- setdiff(bottom10$version, subset_versions)

missing_top10
missing_bottom10

# combine: original D-optimal subset + any missing top10/bottom10 prompts
final_versions <- unique(c(subset_versions, missing_top10, missing_bottom10))

length(final_versions)   # total prompt count after adding the missing ones
final_versions

write.csv(data.frame(version = final_versions), "~/Desktop/LORE/llm_validation_subset_final.csv", row.names = FALSE)

#creating the folder
pdf_folder <- "~/Desktop/LORE/prompt_variants_pdf"

# build expected filenames from your version names
expected_files <- paste0(final_versions_df$version, ".pdf")
source_paths <- file.path(pdf_folder, expected_files)

# check which ones actually exist before copying
exists_check <- file.exists(source_paths)
all(exists_check)
final_versions_df$version[!exists_check]  # any versions with no matching pdf

# create destination folder
subset_folder <- "~/Desktop/LORE/llm_validation_prompts/"
dir.create(subset_folder, recursive = TRUE)

# copy only the ones that exist
copy_success <- file.copy(source_paths[exists_check], subset_folder, overwrite = TRUE)
all(copy_success)

list.files(subset_folder)
length(list.files(subset_folder))  # should match sum(exists_check)
selected_prompts$version[!copy_success]  # any that failed to copy

list.files(subset_folder)
"~/Desktop/LORE/prompt_variants_pdf"

# ============================================================
# generate_prompt_variants_en.R
#
# Same structure as generate_prompt_variants.R, but for the
# English-language prompt components. Fill in the text bodies
# below (base_component, roles, optional_components) with your
# English prompt text, then run.
# ============================================================

library(rmarkdown)
library(purrr)
library(stringr)
library(fs)
library(glue)
library(tinytex)

# ------------------------------------------------------------
# 1. DEFINE YOUR COMPONENTS (fill in English text below)
# ------------------------------------------------------------

base_component <- "Task: Classify why the patient is on a multi-drug regimen (MTR), based on the entire patient chart.
Categories (in descending priority; if multiple reasons apply, the highest one governs):
●	e = Long-acting therapy / injectables
●	a = Resistance / mutations (e.g., codes like M184V or K103)
●	b = Detectable viral load: high viral load / virologic failure / low-level viremia, blips + add-on therapy, but susceptible virus (no resistance)
●	c = Side effects/toxicity / avoidance of toxicity/side effects at any point in time (e.g., including pregnancy and breastfeeding)
●	f = Patient preference (e.g., satisfaction with therapy)
●	d = unclear (only if none of the above categories is substantiated by the chart)
Priority order (descending): e > a > b > c > f > d
"

roles <- list(
  
  role_0 = ""
  
  ,
  
  role_1 = "“You are an experienced Clinical Data Abstractor, specialized in the structured evaluation of patient charts 
  in the field of HIV/infectious disease according to a fixed classification scheme.”
"
,

role_2 = "You are an experienced infectious disease physician specialized in antiretroviral therapy (ART) and multi-drug regimens
in HIV patients; you analyze the charts according to a fixed classification scheme.
"
,

role_3 = "You are a coding specialist, specialized in the retrospective 
categorization of clinical courses according to a fixed classification scheme.”
"

)


optional_components <- list(
  
  step_by_step = 
    "Classify the patient chart step by step"
  
  ,
  
  rules = "
●	Consider the entire chart over time, not just the current status. A reason still counts even if it was documented at an earlier point in time and is no longer currently relevant.
●	Choose the category with the highest priority according to the list above, regardless of when it appears chronologically in the chart.
●	Ignore only the previous chat history of this conversation (not the history within the patient record itself).
●	Use category d (unclear) only if the chart does not substantiate any of the reasons a, b, c, e, f.

"
,

Instructions = "
●	Complete screening: Read the entire chart chronologically. Identify EVERY text passage that points to one of the reasons a, b, c, e, or f — regardless of whether that reason is still currently relevant or was only documented at an earlier point in time.
●	Listing of supporting passages: For each identified category, create a short list of supporting passages (timepoint + brief quote or paraphrase from the chart) that support that category.
●	Candidate list: Summarize which categories (from a, b, c, e, f) are supported by at least one passage in the chart.
●	Prioritization: Apply the ranking e > a > b > c > f > d to the candidate list and determine the highest-priority applicable category.
●	Special case d: If no category (a, b, c, e, f) could be substantiated by the chart in step 3, choose d = unclear.

"
,

#####EXAMPLES FOR ONE-SHOT and FEW-SHOT###############

example_1 = "2021: Switch from a TDF-containing regimen to TAF, despite no manifest nephrotoxicity being present. 
Rationale documented in the entry: prophylactic switch due to borderline eGFR, to avoid renal toxicity. 
2023–2026: eGFR stable, no further abnormalities, regimen unchanged.
→ Correct answer: c — the switch was not made because of a side effect that had already occurred, 
but as prevention; this also counts as c, even though nothing abnormal has been documented since.
"
,

example_2 = "High viral load / virologic failure / low-level viremia, blips + add-on therapy, but susceptible virus 
(no resistance). 2020: Single blip (viral load briefly 150 copies/ml), followed by add-on of an additional agent to 
intensify the regimen. Resistance testing at this time: no mutations detectable, virus remained susceptible to all drug classes. 
2021–2026: continuously suppressed under the intensified regimen.
→ Correct answer: b — a blip with subsequent treatment intensification, but explicitly 
WITHOUT detectable resistance, meets the definition of category b and not category a; 
the absence of resistance mutations is the decisive difference from category a here.

"
,

example_3 = "2022: Physician suggests simplification to a modern two-drug or single-tablet regimen; 
a switch would be medically unproblematic. Patient declines and wants to stay on the existing, 
long-established multi-drug regimen out of habit. Documented: switch medically possible, 
patient wishes on their own accord to remain on the current regimen. 2023–2026: 
no further attempt at switching, regimen continued unchanged.
→ Correct answer: f — the patient remains on the MTR not out of medical necessity 
(no resistance, no side effects, no failure), but because they explicitly wish to; 
thus patient preference is the reason for the continuation of the multi-drug regimen.

"

)

# ------------------------------------------------------------
# 2. CHOOSE WHICH COMBINATIONS TO GENERATE
# ------------------------------------------------------------

example_names <- c("example_1", "example_2", "example_3")
free_addon_names <- setdiff(names(optional_components), example_names)

free_addon_combos <- map(0:length(free_addon_names), ~ combn(free_addon_names, .x, simplify = FALSE)) |>
  unlist(recursive = FALSE)

example_modes <- list(
  character(0),
  "example_1",
  c("example_1", "example_2", "example_3")
)

combo_list <- cross3(names(roles), free_addon_combos, example_modes) |>
  map(~ list(role = .x[[1]], addons = c(.x[[2]], .x[[3]])))


# ------------------------------------------------------------
# 3. ASSEMBLE PROMPT TEXT FOR A GIVEN COMBINATION
# ------------------------------------------------------------
build_prompt_text <- function(role_name, addon_names) {
  parts <- c(roles[[role_name]], base_component, optional_components[addon_names])
  paste(parts, collapse = "\n")
}

# note the "_en" suffix appended to every version label here
version_label <- function(role_name, addon_names) {
  if (length(addon_names) == 0) return(paste0(role_name, "_v0_base_en"))
  paste0(role_name, "_v_", paste(addon_names, collapse = "_"), "_en")
}

# ------------------------------------------------------------
# 4. RENDER ONE PROMPT VERSION TO PDF
# ------------------------------------------------------------
render_prompt_pdf <- function(role_name, addon_names, out_dir) {
  
  label <- version_label(role_name, addon_names)
  prompt_text <- build_prompt_text(role_name, addon_names)
  
  rmd_content <- glue(
    "---\n",
    "output:\n",
    "  pdf_document:\n",
    "    latex_engine: xelatex\n",
    "header-includes:\n",
    "  - \\pagenumbering{{gobble}}\n",
    "---\n\n",
    "{prompt_text}\n"
  )
  
  tmp_rmd <- file_temp(ext = "Rmd")
  writeLines(rmd_content, tmp_rmd)
  
  dir_create(out_dir)
  out_file <- path(out_dir, paste0(label, ".pdf"))
  
  render(
    input = tmp_rmd,
    output_file = path_file(out_file),
    output_dir = out_dir,
    quiet = TRUE
  )
  
  file_delete(tmp_rmd)
  out_file
}

# ------------------------------------------------------------
# 5. RUN: GENERATE ALL VERSIONS + A MANIFEST TO LOG RESULTS IN
# ------------------------------------------------------------

output_dir <- file.path(Sys.getenv("HOME"), "Desktop", "prompt_variants_pdf_en")
dir_create(output_dir)

manifest <- map_dfr(combo_list, function(combo) {
  message("Rendering: ", version_label(combo$role, combo$addons))
  pdf_path <- render_prompt_pdf(combo$role, combo$addons, output_dir)
  tibble::tibble(
    version = version_label(combo$role, combo$addons),
    role = combo$role,
    addons = if (length(combo$addons) == 0) "none" else paste(combo$addons, collapse = ", "),
    pdf_path = as.character(pdf_path),
    n_cases_tested = NA_integer_,
    n_correct = NA_integer_,
    accuracy = NA_real_,
    notes = NA_character_
  )
})

write.csv(manifest, path(output_dir, "manifest_en.csv"), row.names = FALSE)

message(glue("Generated {nrow(manifest)} prompt versions in '{output_dir}/'."))
