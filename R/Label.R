llm_gs <-read.csv("~/Desktop/LORE/LLM Trial Excel files/mtr_joined_LLM_first Pass.csv")
colnames(llm_gs) = tolower(colnames(llm_gs))

names <- read.csv("~/Desktop/LORE/LLM Trial Excel files/Labels Patients.csv")
colnames(names) = tolower(colnames(names))

library(dplyr)
library(stringr)
install.packages("stringi")
# extract ID from "KIB-123.pdf" -> 123
names <- names %>%
  mutate(id = as.numeric(sub("^KIB-(\\d+)\\.pdf$", "\\1", name)))


joined <- llm_gs %>%
  left_join(names, by = c("kisim.id" = "id"))

labels <- joined%>%
  select(name, gs)



# base R
names(labels)[names(labels) == "name"] <- "document_id"
names(labels)[names(labels) == "gs"] <- "label"

labels$label <- chartr("bcdefgh", "abcdefg", labels$label)
labels <- labels[labels$label != "/", ]
labels$label[labels$label %in% c("c", "b")] <- "b"


# 4. Verbleibende Kategorien d,e,f,g lückenlos nach c,d,e,f verschieben
labels$label <- chartr("defg", "cdef", labels$label)

#later corrections to the gs
corrections <- read.csv("~/Desktop/LORE/mostly wrong with corrections.csv")  # adjust path/filename
colnames(corrections) = tolower(colnames(corrections))

labels <- labels %>%
  left_join(corrections %>% select(document_id, what.it.should.be), by = "document_id") %>%
  mutate(what.it.should.be = tolower(trimws(what.it.should.be))) %>%
  mutate(label = ifelse(!is.na(what.it.should.be), what.it.should.be, label)) %>%
  select(-what.it.should.be)

write.csv(labels, "~/Desktop/labels.csv", row.names = FALSE)


# ============================================================
# Adjudication rounds on top of the corrected labels
#   round 1: third reviewer for the 7 cases the merge rules could not resolve
#   round 2: re-review of 109 cases by BB, reconciled by rules
#            (e present -> e; a present -> a; one reviewer unclear -> other
#             category; remaining 5 decided by third review)
# ============================================================
labels$label_original <- labels$label
labels$changed_in     <- NA_character_

# apply changes, checking each case still has the expected old label
apply_changes <- function(lab, changes, round_name) {
  idx <- match(changes$document_id, lab$document_id)
  if (anyNA(idx)) stop(round_name, ": case not found: ",
                       paste(changes$document_id[is.na(idx)], collapse = ", "))
  wrong <- lab$label[idx] != changes$old
  if (any(wrong)) stop(round_name, ": unexpected old label for ",
                       paste(changes$document_id[wrong], collapse = ", "))
  lab$label[idx]      <- changes$new
  lab$changed_in[idx] <- round_name
  message(round_name, ": ", nrow(changes), " cases changed")
  lab
}

# ---- round 1: third reviewer (7 cases; 3 confirmed, 4 changed) ----
round1 <- data.frame(
  document_id = c("KIB-5049431.pdf", "KIB-5101263.pdf", "KIB-10217265.pdf", "KIB-7655797.pdf"),
  old         = c("c", "b", "e", "f"),
  new         = c("b", "c", "a", "c")
)
labels <- apply_changes(labels, round1, "round1_third_reviewer")

# ---- round 2: BB re-review of 109 cases (25 changed) ----
round2 <- read.table(header = TRUE, stringsAsFactors = FALSE, text = '
document_id       old new rule
KIB-354678.pdf    c   b   agree
KIB-453064.pdf    c   b   agree
KIB-1583921.pdf   b   a   agree
KIB-2564645.pdf   c   a   a_present
KIB-3781011.pdf   c   a   agree
KIB-3942309.pdf   b   f   third_review
KIB-4476107.pdf   d   c   other_vs_unclear
KIB-4687531.pdf   c   a   a_present
KIB-6095607.pdf   c   b   agree
KIB-6182496.pdf   b   c   agree
KIB-6217788.pdf   c   f   third_review
KIB-6451462.pdf   e   a   agree
KIB-6632122.pdf   c   f   third_review
KIB-6666388.pdf   c   b   agree
KIB-10038556.pdf  c   a   a_present
KIB-10082114.pdf  a   b   agree
KIB-10244969.pdf  f   a   a_present
KIB-10255825.pdf  c   a   a_present
KIB-10336106.pdf  b   c   agree
KIB-10393279.pdf  d   c   other_vs_unclear
KIB-10393352.pdf  c   a   a_present
KIB-10492679.pdf  d   c   other_vs_unclear
KIB-10506527.pdf  d   c   other_vs_unclear
KIB-10525542.pdf  f   c   agree
KIB-10990105.pdf  f   c   third_review
')
labels <- apply_changes(labels, round2, "round2_BB_review")

# ---- checks ----
stopifnot(nrow(labels) == 377, !anyDuplicated(labels$document_id))
table(labels$changed_in, useNA = "ifany")   # round1 4, round2 25, NA 348
table(labels$label)                         # a 141, b 36, c 85, d 10, e 94, f 11

# audit trail (label before the two rounds, final label, which round changed it)
write.csv(labels, "~/Desktop/LORE/labels_audit.csv", row.names = FALSE)

# final labels, same format as before
write.csv(labels[, c("document_id", "label")], "~/Desktop/labels.csv", row.names = FALSE)


# methods paper, looking at the the overlap between me and katarina


library(data.table)
setDT(llm_gs)

# split multi-category cells like "b+d+e" into sets
split_cat <- function(x) strsplit(x, "\\+")

llm_gs[, `:=`(
  set_lb = split_cat(cat_lb),
  set_kv = split_cat(cat_kv)
)]

llm_gs[, `:=`(
  exact_match = mapply(function(a, b) identical(sort(a), sort(b)), set_lb, set_kv),
  any_overlap = mapply(function(a, b) length(intersect(a, b)) > 0, set_lb, set_kv)
)]

# summary
llm_gs[, .(
  n = .N,
  n_exact = sum(exact_match),
  pct_exact = mean(exact_match) * 100,
  n_overlap = sum(any_overlap),
  pct_overlap = mean(any_overlap) * 100
)]

# "a" appearing anywhere, including combos like "a+c"
llm_gs[grepl("(^|\\+)a($|\\+)", cat_kv), .N]

