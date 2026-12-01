# =====================================================================
# 02_score_mercosur_singapore_roo.R
#
# 1. Matches every HS 2017 six-digit line to its rule in Annex 3-B
#    (the most specific entry wins: subheading > heading > chapter).
# 2. Scores each rule with the rules-of-origin restrictiveness index of
#    Ayele, Gasiorek & Tong Koecklin (2023, World Trade Review), 1-10.
# 3. Averages the scores by HS chapter (simple average of HS6 lines).
#
# Inputs
#   data_clean/mercosur_singapore_roo_annex3B_en.csv  (scripts 01 + 01b)
#   data_raw/product_codes_HS17_V202601.csv           (CEPII BACI list)
#   data_raw/roo_rule_coding_mercosur_singapore.csv   (how each rule is coded)
#
# The coding file is where the judgement sits: one line per distinct rule,
# written in a short code (see section 2). Edit it there, not in this script.
#
# Packages: readr
# =====================================================================

library(readr)

base_dir <- Sys.getenv("ROO_DIR", unset = getwd())   # project folder (open the .Rproj)
roo    <- read_csv(file.path(base_dir, "data_clean", "mercosur_singapore_roo_annex3B_en.csv"),
                   show_col_types = FALSE)
hs17   <- read_csv(file.path(base_dir, "data_raw", "product_codes_HS17_V202601.csv"),
                   col_types = "cc")
coding <- read_csv(file.path(base_dir, "data_raw", "roo_rule_coding_mercosur_singapore.csv"),
                   show_col_types = FALSE, na = "")

# ---- 1. Which HS6 lines does each entry cover? -----------------------
# Reads cells such as "Capitulo 61", "ex 0910", "8413.19, 8413.70",
# "5501 a 5507", "8512 - ex 8514", "1507 to 1515".
# Returns one row per covered block: lowest and highest HS6 code, and the
# level (chapter / heading / subheading) that sets the priority.
pad_lo <- function(code) { d <- gsub("\\D", "", code); substr(paste0(d, "000000"), 1, 6) }
pad_hi <- function(code) { d <- gsub("\\D", "", code); substr(paste0(d, "999999"), 1, 6) }

parse_cell <- function(cell) {
  out <- list()
  x <- gsub("Cap.tulo\\s*", "CH", cell)        # "Capitulo 61" -> "CH61"
  # chapters, including "CH76 77"
  ch <- regmatches(x, regexpr("CH\\d+(\\s+\\d{2}(?!\\d))*", x, perl = TRUE))
  if (length(ch)) {
    for (c2 in regmatches(ch, gregexpr("\\d+", ch))[[1]]) {
      c2 <- sprintf("%02d", as.integer(c2))
      out[[length(out) + 1]] <- data.frame(lo = paste0(c2, "0000"),
                                           hi = paste0(c2, "9999"), level = 1)
    }
    x <- sub("CH\\d+(\\s+\\d{2}(?!\\d))*", " ", x, perl = TRUE)
  }
  code <- "\\d{4}(?:\\.\\d{2})?"
  # ranges: "a", "to", "-" (an "ex" before either end is ignored here)
  rng <- paste0("(", code, ")\\s*(?:-|\\ba\\b|\\bto\\b)\\s*(?:ex\\s*)?(", code, ")")
  m <- regmatches(x, gregexpr(rng, x, perl = TRUE))[[1]]
  for (r in m) {
    ends <- regmatches(r, gregexpr(code, r, perl = TRUE))[[1]]
    lvl  <- if (grepl("\\.", ends[1]) || grepl("\\.", ends[2])) 3 else 2
    out[[length(out) + 1]] <- data.frame(lo = pad_lo(ends[1]), hi = pad_hi(ends[2]), level = lvl)
  }
  x <- gsub(rng, " ", x, perl = TRUE)
  # single headings / subheadings
  for (s in regmatches(x, gregexpr(code, x, perl = TRUE))[[1]]) {
    out[[length(out) + 1]] <- data.frame(lo = pad_lo(s), hi = pad_hi(s),
                                         level = if (grepl("\\.", s)) 3 else 2)
  }
  out <- do.call(rbind, out)
  # "ex 3808 3808.91": the heading only introduces its subheading, so drop
  # a heading when the same cell also lists a subheading of it
  if (!is.null(out)) {
    sub_heads <- substr(out$lo[out$level == 3], 1, 4)
    out <- out[!(out$level == 2 & substr(out$lo, 1, 4) %in% sub_heads &
                 out$hi == pad_hi(substr(out$lo, 1, 4))), ]
  }
  out
}

blocks <- do.call(rbind, lapply(seq_len(nrow(roo)), function(i) {
  b <- parse_cell(roo$code_raw_pt[i]); b$entry <- roo$entry[i]; b
}))

# ---- 2. Score each distinct rule --------------------------------------
# Codes used in the coding file. Alternatives are joined by " | " (OR),
# requirements that must all be met by " & " (AND).
#   WO        wholly obtained                                    1    (paper)
#   AH        any heading, no exception                          1    (paper)
#   CTSH      change of subheading                               3    (paper)
#   CTH       change of heading                                  6    (paper)
#   CC        change of chapter                                  9    (paper)
#   CTH_EXC   change of heading, with named exceptions         6.5    (paper: at least 6.5)
#   CC_EXC    change of chapter, with named exceptions          10    (paper)
#   CTH_ALLOW change of heading, with an allowance               5    (paper: at most 5)
#   VA:x      at most x% non-originating value (or weight)  8.5 - 0.1(x - 15)
#             -> 15% = 8.5, 40% = 6, 70% = 3, as in the paper, straight line between
#   SP        specific process / specific materials              6    (paper baseline)
#   ORIG      named inputs must be originating                   1    (like WO, for those inputs)
#   --- our own assumptions, change them here ---
#   AH_EXC    any heading/chapter except named inputs (product's own heading not excluded)
#   CTSH_EXC  change of subheading, with named exceptions
#   TEX:n     textile processes, n = number of stages required
#             (fibre extrusion or spinning / fabric formation / making-up)
#   NONE      not scored (e.g. 6308 sets)
scores <- c(WO = 1, AH = 1, ORIG = 1, CTSH = 3, CTH = 6, CC = 9,
            CTH_EXC = 6.5, CC_EXC = 10, CTH_ALLOW = 5, SP = 6,
            AH_EXC = 6, CTSH_EXC = 3.5,
            "TEX:1" = 6, "TEX:2" = 8, "TEX:3" = 9.5)

component_score <- function(cmp) {
  cmp <- trimws(cmp)
  if (grepl("^VA:", cmp)) {
    x <- as.numeric(sub("VA:", "", cmp))
    return(min(10, max(1, 8.5 - 0.1 * (x - 15))))
  }
  if (!cmp %in% names(scores)) stop("Unknown code in coding file: ", cmp)
  unname(scores[cmp])
}

score_rule <- function(coding_string) {
  if (is.na(coding_string) || coding_string == "NONE") return(NA_real_)
  alts <- strsplit(coding_string, "\\|")[[1]]
  alt_scores <- vapply(alts, function(a) {
    parts <- vapply(strsplit(a, "&")[[1]], component_score, numeric(1))
    # Requirements that must all be met: never below 6 (paper)
    if (length(parts) > 1) max(6, max(parts)) else parts
  }, numeric(1))
  if (length(alt_scores) == 1) return(alt_scores)
  # Choice of rules: score the easiest, minus 1 if the next-easiest is
  # within 2 points, minus 0.5 if further away; never below 1 (paper)
  s <- sort(alt_scores)
  max(1, s[1] - if (s[2] - s[1] <= 2) 1 else 0.5)
}

coding$score <- vapply(coding$coding, score_rule, numeric(1))
roo$score  <- coding$score[match(roo$rule_pt, coding$rule_pt)]
roo$coding <- coding$coding[match(roo$rule_pt, coding$rule_pt)]
if (any(is.na(roo$coding))) warning("Rules with no line in the coding file: ",
                                    paste(roo$entry[is.na(roo$coding)], collapse = ", "))

# ---- 3. Match every HS6 line to its most specific entry --------------
hs6 <- hs17$code
matches <- do.call(rbind, lapply(seq_len(nrow(blocks)), function(k) {
  hit <- hs6[hs6 >= blocks$lo[k] & hs6 <= blocks$hi[k]]
  if (length(hit)) data.frame(hs6 = hit, entry = blocks$entry[k], level = blocks$level[k])
}))
matches <- unique(matches)
best <- tapply(matches$level, matches$hs6, max)
matches <- matches[matches$level == best[matches$hs6], ]

matches <- merge(matches, roo[, c("entry", "hs_code_en", "ex_code", "rule_type",
                                  "coding", "score", "notes_en", "rule_en")],
                 by = "entry")

# An HS6 line with several rules (sub-rows, or 3808.91 with one rule for
# Argentina/Paraguay/Uruguay and another for Brazil): average the scores,
# as the paper does for national tariff lines within one HS6 line.
hs6_scores <- do.call(rbind, lapply(split(matches, matches$hs6), function(d) {
  data.frame(hs6 = d$hs6[1],
             score = if (all(is.na(d$score))) NA else mean(d$score, na.rm = TRUE),
             n_rules = nrow(d),
             level_matched = c("chapter", "heading", "subheading")[d$level[1]],
             entries = paste(unique(d$entry), collapse = ";"),
             annex_code = paste(unique(d$hs_code_en), collapse = " | "),
             ex_code = any(d$ex_code),
             rule_type = paste(unique(d$rule_type), collapse = " | "),
             coding = paste(unique(d$coding), collapse = " | "),
             country_specific = any(grepl("Applicable", d$notes_en)),
             rule_en = paste(unique(d$rule_en), collapse = " || "))
}))

hs6_scores <- merge(data.frame(hs6 = hs17$code, description = hs17$description),
                    hs6_scores, by = "hs6", all.x = TRUE)
hs6_scores$chapter <- substr(hs6_scores$hs6, 1, 2)
hs6_scores$unmatched <- is.na(hs6_scores$entries)

# ---- 4. Chapter averages ---------------------------------------------
chap <- aggregate(score ~ chapter, data = hs6_scores, FUN = mean)
chap$n_hs6 <- as.vector(table(hs6_scores$chapter[!is.na(hs6_scores$score)])[chap$chapter])
chap$agreement <- "MERCOSUR-Singapore"
chap$score <- round(chap$score, 2)

# ---- 5. Save -----------------------------------------------------------
out_hs6  <- file.path(base_dir, "output", "roo_ri_hs6_mercosur_singapore.csv")
out_chap <- file.path(base_dir, "output", "roo_ri_chapter_mercosur_singapore.csv")
dir.create(dirname(out_hs6), showWarnings = FALSE)
write_excel_csv(hs6_scores, out_hs6)
write_excel_csv(chap[, c("agreement", "chapter", "score", "n_hs6")], out_chap)

cat("HS6 lines:", nrow(hs6_scores),
    "| matched:", sum(!hs6_scores$unmatched),
    "| unmatched:", sum(hs6_scores$unmatched),
    "| scored:", sum(!is.na(hs6_scores$score)), "\n")
cat("Average index (all HS6 lines):", round(mean(hs6_scores$score, na.rm = TRUE), 2), "\n")
cat("Saved:", out_hs6, "\n       ", out_chap, "\n")
