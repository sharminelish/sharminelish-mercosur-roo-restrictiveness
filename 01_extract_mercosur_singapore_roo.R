# =====================================================================
# 01_extract_mercosur_singapore_roo.R
#
# Turns Annex 3-B (product-specific rules of origin) of the
# MERCOSUR-Singapore FTA, Portuguese PDF from Siscomex, into a clean table:
#   one row per rule entry: HS code(s) | description | rule | notes
# and tags each rule by type (WO, CC, CTH, CTSH, value content,
# specific process, alternatives, exceptions, combined requirements).
#
# Scoring with the Ayele, Gasiorek & Tong Koecklin (2023) scale and
# expanding to HS6 lines are the next step (script 02).
#
# Packages: pdftools, readr   ->  install.packages(c("pdftools", "readr"))
# =====================================================================

library(pdftools)
library(readr)

# Patterns below use "." in place of accented letters, so they work in any locale

# ---- 0. Paths ------------------------------------------------------
base_dir <- Sys.getenv("ROO_DIR", unset = getwd())   # project folder (open the .Rproj)
# The Portuguese Annex 3-B PDF in data_raw: any name starting
# "Mercosur_singapore_Roo" (e.g. "Mercosur_singapore_Roo_3B_portuguese.pdf")
pdf_file <- list.files(file.path(base_dir, "data_raw"), full.names = TRUE,
                       pattern = "(?i)^mercosur_singapore_roo.*\\.pdf$")
if (length(pdf_file) != 1) stop("Expected one Portuguese Annex 3-B PDF in data_raw, found: ",
                                length(pdf_file), " ", paste(basename(pdf_file), collapse = ", "))
out_dir  <- file.path(base_dir, "data_clean")
dir.create(out_dir, showWarnings = FALSE)

# ---- 1. Read every word with its position on the page -------------
pages <- pdf_data(pdf_file)
w <- do.call(rbind, lapply(seq_along(pages), function(i) {
  p <- pages[[i]]; p$page <- i; p
}))

# Drop the title/header on page 1 and the page numbers at the bottom
w <- subset(w, !(page == 1 & y < 95) & y < 800)

# ---- 2. Assign each word to a column -------------------------------
# Column edges measured from the PDF (A4, points):
#   HS code < 110 | description 110-255 | rule 255-448 | notes >= 448
#   (notes, where there are any, start at x = 437)
#
# In chapters 84-96 some long descriptions run on past their cell, so
# description words sit on top of the rule text on the same line. Words
# are therefore followed as "chains": a word whose left edge starts about
# one space after the end of the previous description word continues the
# description; otherwise it belongs to the rule (or, far right, the notes).
# Rule lines always start exactly at x = 259, and notes at x = 437,
# which anchor those chains.
assign_columns <- function(line) {
  line <- line[order(line$x), ]
  line$col <- NA_character_
  line$col[line$x < 110] <- "code"
  line$col[line$x >= 110 & line$x < 255] <- "desc"
  end_of <- function(col) {
    k <- which(line$col == col)
    if (length(k)) max(line$x[k] + line$width[k]) else NA
  }
  fits <- function(gap) !is.na(gap) && gap >= -2.5 && gap <= 5
  for (k in which(line$x >= 255)) {
    gap_desc <- line$x[k] - end_of("desc")
    gap_rule <- line$x[k] - end_of("rule")
    gap_obs  <- line$x[k] - end_of("obs")
    line$col[k] <-
      if (abs(line$x[k] - 259) <= 1.5) "rule"     # rule text is left-aligned at x = 259
      else if (fits(gap_desc) && !(fits(gap_rule) && abs(gap_rule - 2.5) < abs(gap_desc - 2.5))) "desc"
      else if (abs(line$x[k] - 437) <= 0.5) "obs"   # notes are left-aligned at x = 437
      else if (fits(gap_rule)) "rule"
      else if (fits(gap_obs))  "obs"
      else if (line$x[k] < 448) "rule"
      else "obs"
  }
  # Mark lines where description text runs over the rule column
  line$overflow <- any(line$col == "desc" & line$x >= 255)
  line
}
w <- do.call(rbind, lapply(split(w, list(w$page, w$y), drop = TRUE),
                           assign_columns))
w$col <- factor(w$col, levels = c("code", "desc", "rule", "obs"))

# ---- 3. Rebuild text lines within each column ---------------------
w <- w[order(w$page, w$y, w$x), ]
lines <- aggregate(text ~ page + y + col, data = w,
                   FUN = paste, collapse = " ")
lines$pos <- lines$page * 1000 + lines$y      # one vertical axis across pages
overflow_lines <- unique(w[w$overflow, c("page", "y")])
lines$overflow <- paste(lines$page, lines$y) %in%
                  paste(overflow_lines$page, overflow_lines$y)
lines <- lines[order(lines$pos, lines$col), ]

# ---- 4. Find where each rule starts --------------------------------
# A new rule begins with one of these words, unless the line before it
# ends in "OU"/"ou" (or "OR", used once in the annex) for the next
# alternative of the same rule, or "E" (a
# second requirement of the same rule, e.g. Chapter 48).
r <- lines[lines$col == "rule", ]
starter  <- "^(Fabrica|Fia|Extrus|Uma |Todos|Todas|Cada )"
prev_txt <- c("", head(r$text, -1))
r$start  <- grepl(starter, r$text) &
            !grepl("(^|\\s)(OU|ou|E|OR)\\s*$", prev_txt)
starts   <- r$pos[r$start]

# Every line (code, description, rule, notes) belongs to the entry whose
# rule starts at or just above it
lines$entry <- findInterval(lines$pos, starts - 3)
lines$entry[lines$entry == 0] <- 1

collapse_col <- function(column) {
  x <- lines[lines$col == column, ]
  out <- tapply(x$text, x$entry, paste, collapse = " ")
  res <- rep(NA_character_, length(starts))
  res[as.integer(names(out))] <- out
  res
}

roo <- data.frame(
  entry       = seq_along(starts),
  page        = r$page[r$start],
  code_raw    = collapse_col("code"),
  description = collapse_col("desc"),
  rule        = collapse_col("rule"),
  notes       = collapse_col("obs"),
  stringsAsFactors = FALSE
)

# ---- 5. Clean the HS code column ------------------------------------
# Codes repeated at the top of a new page are de-duplicated; entries with
# no code are sub-rows (e.g. "- Outros") and take the code above them.
dedupe <- function(s) {
  if (is.na(s)) return(NA_character_)
  paste(unique(strsplit(s, "\\s+")[[1]]), collapse = " ")
}
roo$code_raw <- vapply(roo$code_raw, dedupe, character(1), USE.NAMES = FALSE)
# A "Capitulo NN" heading with no rule of its own can attach to the entry
# above it (e.g. "8305 Capitulo 84"): keep only the entry's own code
roo$code_raw <- sub("^(.*\\d)\\s+Cap.tulo\\s*\\d+$", "\\1", roo$code_raw)
roo$code_inherited <- is.na(roo$code_raw)
for (i in seq_len(nrow(roo))) {
  if (is.na(roo$code_raw[i]) && i > 1) roo$code_raw[i] <- roo$code_raw[i - 1]
}

roo$ex_code <- grepl("^ex\\b", roo$code_raw, ignore.case = TRUE)
roo$chapter <- ifelse(grepl("Cap.tulo", roo$code_raw),
                      sub(".*Cap.tulo\\s*(\\d+).*", "\\1", roo$code_raw),
                      substr(gsub("[^0-9]", "", roo$code_raw), 1, 2))
roo$chapter <- sprintf("%02d", as.integer(roo$chapter))
roo$hs_codes <- vapply(regmatches(roo$code_raw,
                       gregexpr("\\d{4}(\\.\\d{2})?", roo$code_raw)),
                       paste, character(1), collapse = ";")
roo$hs_codes[roo$hs_codes == ""] <- NA
roo$level <- ifelse(grepl("Cap.tulo", roo$code_raw), "chapter",
             ifelse(grepl("\\d{4}\\.\\d{2}", roo$code_raw), "subheading",
                    "heading"))

# ---- 5b. Hand corrections for rules garbled by overlapping text -----
# In these entries the description runs across the rule in the PDF itself,
# so the words cannot be separated automatically. Rules re-typed from the
# PDF (page in the comment). Accented letters are written as \\u codes
# so the script runs the same on any computer.
va  <- function(p) sprintf(
  "Fabrica\u00e7\u00e3o na qual o valor de todos os materiais utilizados n\u00e3o exceda %d%% do pre\u00e7o ex-works do produto", p)
cth <- function(extra = "") paste0(
  "Fabrica\u00e7\u00e3o a partir de materiais de qualquer posi\u00e7\u00e3o, exceto a do produto", extra)
fixes <- c(
  "8427" = va(40),                                                  # p.17
  "8428" = paste(cth(" e da posi\u00e7\u00e3o 84.31"), "OU", va(50)),         # p.17
  "8429" = va(40),                                                  # p.17
  "8438" = paste(cth(), "OU", va(45)),                              # p.17
  "8445" = va(40),                                                  # p.18
  "8461" = va(50),                                                  # p.19
  "8462" = paste(cth(" e da posi\u00e7\u00e3o 84.66"), "OU", va(50)),         # p.19
  "8471" = paste(cth(" e da posi\u00e7\u00e3o 84.73"), "OU", va(50)),         # p.20
  "8474" = paste(cth(), "OU", va(45)),                              # p.20
  "8484" = paste(cth(), "OU", va(50)),                              # p.21
  "8503" = paste(cth(), "OU", va(50)),                              # p.22
  "8527" = va(40),                                                  # p.26
  "9003" = va(40),                                                  # p.28
  "9014" = va(40),                                                  # p.28
  "9023" = va(40),                                                  # p.29
  "9028" = va(45),                                                  # p.29
  "ex 9029" = va(45)                                                # p.29
)
roo$fixed_by_hand <- roo$code_raw %in% names(fixes)
roo$rule[roo$fixed_by_hand] <- fixes[roo$code_raw[roo$fixed_by_hand]]

# The same overlap damaged these descriptions; full text from the PDF.
# (Some end abruptly, e.g. "... rolos ou c": they are cut off in the PDF itself.)
desc_fixes <- c(
  "8427" = "Empilhadeiras; outros ve\u00edculos para movimenta\u00e7\u00e3o de carga e semelhantes, equipados com dispositivos de eleva\u00e7\u00e3o.",
  "8428" = "Outras m\u00e1quinas e aparelhos de eleva\u00e7\u00e3o, de carga, de descarga ou de movimenta\u00e7\u00e3o (por exemplo, elevadores, escadas rolantes, transportadores, telef\u00e9ricos).",
  "8429" = "Bulldozers, angledozers, niveladores, raspo-transportadores (scrapers), p\u00e1s mec\u00e2nicas, escavadores, carregadores e p\u00e1s carregadoras, compactadores e rolos ou c",
  "8438" = "M\u00e1quinas e aparelhos n\u00e3o especificados nem compreendidos noutras posi\u00e7\u00f5es do presente Cap\u00edtulo, para prepara\u00e7\u00e3o ou fabrica\u00e7\u00e3o industrial de alimentos ou de",
  "8445" = "M\u00e1quinas para prepara\u00e7\u00e3o de mat\u00e9rias t\u00eaxteis; m\u00e1quinas para fia\u00e7\u00e3o, dobragem ou tor\u00e7\u00e3o, de mat\u00e9rias t\u00eaxteis e outras m\u00e1quinas e aparelhos para fabrica\u00e7\u00e3o de f",
  "8461" = "M\u00e1quinas-ferramentas para aplainar, plainas-limadoras, m\u00e1quinas-ferramentas para escatelar, brochar, cortar ou acabar engrenagens, serrar, seccionar e outras m",
  "8462" = "M\u00e1quinas-ferramentas (incluindo as prensas) para forjar ou estampar, martelos, martelos-pil\u00f5es e martinetes, para trabalhar metais (excluindo os laminadores); m",
  "8471" = "M\u00e1quinas autom\u00e1ticas para processamento de dados e suas unidades; leitores magn\u00e9ticos ou \u00f3pticos, m\u00e1quinas para registrar dados em suporte sob forma codifi",
  "8474" = "M\u00e1quinas e aparelhos para selecionar, peneirar, separar, lavar, esmagar, moer, misturar ou amassar terras, pedras, min\u00e9rios ou outras subst\u00e2ncias minerais s\u00f3lida",
  "8484" = "Juntas metalopl\u00e1sticas; jogos ou sortidos de juntas de composi\u00e7\u00f5es diferentes, apresentados em bolsas, envelopes ou embalagens semelhantes; juntas de veda\u00e7\u00e3o",
  "8503" = "Partes reconhec\u00edveis como exclusiva ou principalmente destinadas \u00e0s m\u00e1quinas das posi\u00e7\u00f5es 85.01 ou 85.02.",
  "8527" = "Aparelhos receptores para radiodifus\u00e3o, mesmo combinados num mesmo inv\u00f3lucro, com um aparelho de grava\u00e7\u00e3o ou de reprodu\u00e7\u00e3o de som, ou com um rel\u00f3gio",
  "9003" = "Arma\u00e7\u00f5es para \u00f3culos e artigos semelhantes, e suas partes.",
  "9023" = "Instrumentos, aparelhos e modelos, concebidos para demonstra\u00e7\u00e3o (por exemplo, no ensino e nas exposi\u00e7\u00f5es), n\u00e3o suscet\u00edveis de outros usos.",
  "9028" = "Contadores de gases, de l\u00edquidos ou de eletricidade, incluindo os aparelhos para a sua aferi\u00e7\u00e3o.",
  "ex 9029" = "Outros contadores (por exemplo, contadores de voltas, contadores de produ\u00e7\u00e3o, tax\u00edmetros, totalizadores de caminho percorrido, pod\u00f4metros); indicadores de ve"
)
roo$description[roo$code_raw %in% names(desc_fixes)] <-
  desc_fixes[roo$code_raw[roo$code_raw %in% names(desc_fixes)]]

# ---- 6. Tag the type of rule ----------------------------------------
txt <- roo$rule
roo$WO   <- grepl("totalmente obtid|inteiramente obtid|totamente obtid", txt, ignore.case = TRUE)
roo$CC   <- grepl("qualquer cap.tulo", txt, ignore.case = TRUE)
roo$CTH  <- grepl("qualquer posi", txt, ignore.case = TRUE)
roo$CTSH <- grepl("qualquer subposi", txt, ignore.case = TRUE)
roo$SP   <- grepl("Fia..o|Extrus|rea..o qu.mica|tecelagem|croch|tric.(/| e )",
                  txt, ignore.case = TRUE)

# Value content: all percentages in the rule (max non-originating share)
pct <- regmatches(txt, gregexpr("\\d+\\s*%", txt))
roo$VA_pct <- vapply(pct, function(p)
  if (length(p)) paste(gsub("\\s", "", p), collapse = ";") else NA_character_,
  character(1))
roo$VA <- !is.na(roo$VA_pct)

# Alternatives ("OU" in capitals), exceptions that name specific codes
# ("exceto a das posicoes 0201, 0202..."), and combined requirements
roo$alternative <- grepl("\\b(OU|OR)\\b", txt)
roo$exception   <- grepl("exceto[^.]*\\d{4}", txt, ignore.case = TRUE)
roo$combined    <- grepl("em que:|combinad", txt, ignore.case = TRUE) |
                   grepl("\\sE\\s", txt)        # capital "E" joins two requirements

roo$rule_type <- apply(roo[, c("WO", "CC", "CTH", "CTSH", "VA", "SP")], 1,
                       function(z) paste(names(z)[z], collapse = "+"))
roo$rule_type[roo$rule_type == ""] <- "other"

# Entries where description text overlaps the rule text in the PDF and
# the rule may still contain stray description words: check these by hand
ov <- tapply(lines$overflow, lines$entry, any)
roo$overlap <- FALSE
roo$overlap[as.integer(names(ov))] <- ov

# An overlapping entry is fine if its rule is made only of the standard
# wordings (value content and/or change of heading/subheading/chapter)
standard <- paste0(
  "^(Fabrica..o na qual o valor de todos os materiais (n.o origin.rios )?",
  "utilizados n.o exced[ae] \\d+ ?% do pre.o ex-works do produto",
  "|Fabrica..o a partir de materiais de qualquer (posi..o|subposi..o|cap.tulo), ",
  "exceto (a|o) do produto( e da posi..o \\d{2}\\.\\d{2})?)$")
is_standard <- vapply(strsplit(trimws(roo$rule), "\\s+(OU|OR)\\s+"),
                      function(parts) all(grepl(standard, trimws(parts))),
                      logical(1))
# A rule part that starts "Fabricacao" but is not followed by one of the
# usual wordings has picked up stray words, even where no overlap was seen
parts <- strsplit(trimws(roo$rule), "\\s+(OU|OR|E)\\s+")
bad_opening <- vapply(parts, function(p) any(grepl("^Fabrica..o", p) &
  !grepl("^Fabrica..o(:| a partir| na qual| ma qual| em que| em qual)", p)),
  logical(1))
roo$overlap <- (roo$overlap & !is_standard | bad_opening) & !roo$fixed_by_hand

# Rows worth checking by hand
roo$check <- roo$code_inherited | roo$rule_type == "other" |
             is.na(roo$description) | !is.na(roo$notes) | roo$overlap

# ---- 7. Save ---------------------------------------------------------
out_file <- file.path(out_dir, "mercosur_singapore_roo_annex3B.csv")
write_excel_csv(roo, out_file)          # UTF-8 that Excel opens correctly

cat("Entries extracted:", nrow(roo), "\n")
cat("Rows flagged for checking:", sum(roo$check), "\n\n")
print(sort(table(roo$rule_type), decreasing = TRUE))
cat("\nSaved to:", out_file, "\n")
