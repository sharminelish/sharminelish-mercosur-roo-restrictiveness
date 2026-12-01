# =====================================================================
# 01b_add_official_english.R
#
# Adds the OFFICIAL English text of Annex 3-B (MERCOSUR-Singapore FTA) to
# the table made by script 01, and checks the two language versions
# against each other, row by row.
#
#   input : data_clean/mercosur_singapore_roo_annex3B.csv          (script 01)
#           data_raw/Chapter 3 (ROO) - Annex 3-B Product-specific Rules.pdf
#   output: data_clean/mercosur_singapore_roo_annex3B_en.csv
#           data_clean/annex3B_pt_en_check.csv   (the comparison, one row per entry)
#
# The English PDF is cleaner than the Portuguese one (no overlapping text),
# so it is read with the same method and simpler column settings.
#
# Packages: pdftools, readr
# =====================================================================

library(pdftools)
library(readr)

base_dir <- Sys.getenv("ROO_DIR", unset = getwd())   # project folder (open the .Rproj)
pt <- read_csv(file.path(base_dir, "data_clean", "mercosur_singapore_roo_annex3B.csv"),
               show_col_types = FALSE)
# The English Annex 3-B PDF in data_raw: its name starts "Chapter 3 (ROO) - Annex 3-B"
# or "Chapter_3_ROO_-_Annex_3-B" (spaces or underscores both work)
en_pdf <- list.files(file.path(base_dir, "data_raw"), full.names = TRUE,
                     pattern = "(?i)^chapter.?3.*annex.?3-?b.*\\.pdf$")
if (length(en_pdf) != 1) stop("Expected one English Annex 3-B PDF in data_raw, found: ",
                              length(en_pdf), " ", paste(basename(en_pdf), collapse = ", "))

# ---- 1. Read the English PDF -----------------------------------------
# Columns (A4 points): HS code < 125 | description 125-293 |
# rule from x = 297 | notes ("Obs.") from x = 461
pages <- pdf_data(en_pdf)
w <- do.call(rbind, lapply(seq_along(pages), function(i) {
  p <- pages[[i]]; p$page <- i; p
}))
w <- subset(w, !(page == 1 & y < 100) & y < 760)    # title and page numbers

assign_columns <- function(line) {
  line <- line[order(line$x), ]
  line$col <- ifelse(line$x < 125, "code",
              ifelse(line$x < 293, "desc",
              ifelse(line$x >= 460.5, "obs", "rule")))
  line
}
w <- do.call(rbind, lapply(split(w, list(w$page, w$y), drop = TRUE), assign_columns))
w <- w[order(w$page, w$y, w$x), ]
lines <- aggregate(text ~ page + y + col, data = w, FUN = paste, collapse = " ")
lines$pos <- lines$page * 1000 + lines$y
lines <- lines[order(lines$pos), ]

# A rule starts with one of these words, unless the line before ends in
# OR / AND (next alternative or requirement of the same rule).
# "Manufature" is a typo in the English annex (ex 1704.90).
r <- lines[lines$col == "rule", ]
starter <- "^(Manufacture|Manufature|Spinning|Extrusion|All |Each |A chemical|Distillation)"
prev    <- c("", head(r$text, -1))
r$start <- grepl(starter, r$text) & !grepl("(^|\\s)(OR|or|AND)\\s*$", prev)
starts  <- r$pos[r$start]
lines$entry <- pmax(1, findInterval(lines$pos, starts - 3))

collapse_col <- function(column) {
  x <- lines[lines$col == column, ]
  out <- tapply(x$text, x$entry, paste, collapse = " ")
  res <- rep(NA_character_, length(starts))
  res[as.integer(names(out))] <- out
  res
}
en <- data.frame(code_en = collapse_col("code"), description_en = collapse_col("desc"),
                 rule_en = collapse_col("rule"), notes_en = collapse_col("obs"),
                 page_en = r$page[r$start], stringsAsFactors = FALSE)
for (i in seq_len(nrow(en))) {                          # sub-rows take the code above
  if (is.na(en$code_en[i]) && i > 1) en$code_en[i] <- en$code_en[i - 1]
}

# ---- 2. Check the two versions line up -------------------------------
if (nrow(en) != nrow(pt)) {
  stop("English has ", nrow(en), " entries, Portuguese ", nrow(pt),
       ": the versions do not line up one-to-one; check before going on.")
}
digits <- function(x) gsub("\\D", "", x)
same_code <- digits(pt$code_raw) == digits(en$code_en) |
  startsWith(digits(en$code_en), digits(pt$code_raw)) |    # a chapter title attached
  startsWith(digits(pt$code_raw), digits(en$code_en))      # in one version only
if (!all(same_code)) {
  stop("HS codes differ at entries: ", paste(which(!same_code), collapse = ", "))
}

# Compare what the rule requires: thresholds, codes named, rule type
features <- function(t, lang) {
  pct   <- vapply(regmatches(t, gregexpr("\\d+\\s*%", t)), function(p)
             paste(sort(as.integer(gsub("\\D", "", p))), collapse = ","), character(1))
  codes <- vapply(regmatches(t, gregexpr("\\d{4}(\\.\\d{2})?|\\d{2}\\.\\d{2}", t)), function(p)
             paste(sort(unique(gsub("\\.", "", p))), collapse = ","), character(1))
  if (lang == "pt") {
    data.frame(pct, codes,
               heading    = grepl("qualquer posi", t),
               subheading = grepl("qualquer subposi", t),
               chapter    = grepl("qualquer cap", t),
               wholly     = grepl("totalmente obtid|inteiramente obtid|totamente obtid", t),
               n_or       = lengths(regmatches(t, gregexpr("\\b(OU|OR)\\b", t))),
               exception  = grepl("exceto", t))
  } else {
    data.frame(pct, codes,
               heading    = grepl("any heading", t, ignore.case = TRUE),
               subheading = grepl("any sub-?heading", t, ignore.case = TRUE),
               chapter    = grepl("any chapter", t, ignore.case = TRUE),
               wholly     = grepl("wholly obtained", t, ignore.case = TRUE),
               n_or       = lengths(regmatches(t, gregexpr("\\bOR\\b", t))),
               exception  = grepl("except", t, ignore.case = TRUE))
  }
}
fp <- features(pt$rule, "pt")
fe <- features(en$rule_en, "en")
differ <- sapply(names(fp), function(n) fp[[n]] != fe[[n]])

check <- data.frame(entry = pt$entry, page_pt = pt$page, page_en = en$page_en,
                    code_pt = pt$code_raw, code_en = en$code_en,
                    pt_en_differ = rowSums(differ) > 0,
                    differs_in = apply(differ, 1, function(z) paste(names(fp)[z], collapse = ", ")),
                    rule_pt = pt$rule, rule_en = en$rule_en)
write_excel_csv(check, file.path(base_dir, "data_clean", "annex3B_pt_en_check.csv"))

# ---- 3. Write the table with the official English -------------------
roo <- cbind(pt, en[, c("code_en", "description_en", "rule_en", "notes_en")])
roo$pt_en_differ <- check$pt_en_differ
roo$check <- roo$check | roo$pt_en_differ
names(roo)[names(roo) == "code_en"] <- "hs_code_en"

first <- c("entry", "page", "hs_code_en", "chapter", "hs_codes", "level", "ex_code",
           "description_en", "rule_en", "notes_en")
tags  <- c("rule_type", "WO", "CC", "CTH", "CTSH", "VA", "VA_pct", "SP",
           "alternative", "exception", "combined",
           "check", "pt_en_differ", "code_inherited", "overlap", "fixed_by_hand")
ptc   <- c("code_raw", "description", "rule", "notes")
roo_en <- roo[, c(first, tags, ptc)]
names(roo_en)[names(roo_en) %in% ptc] <- paste0(ptc, "_pt")
write_excel_csv(roo_en, file.path(base_dir, "data_clean", "mercosur_singapore_roo_annex3B_en.csv"))

cat("Entries:", nrow(roo_en), "| HS codes line up: all",
    "| rules that differ between Portuguese and English:", sum(check$pt_en_differ), "\n")
if (any(check$pt_en_differ)) print(check[check$pt_en_differ, c("entry", "code_en", "differs_in")])
