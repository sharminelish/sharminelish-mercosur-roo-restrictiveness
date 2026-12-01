# Rules-of-origin restrictiveness: MERCOSUR–Singapore FTA

How hard is it for a product to qualify for the tariff preferences of the
MERCOSUR–Singapore Free Trade Agreement? This project turns every
product-specific rule of origin in the agreement (Annex 3-B) into a
**restrictiveness score from 1 (easy to qualify) to 10 (very hard)** for all
5,384 HS 2017 six-digit products, following the method of
Ayele, Gasiorek & Tong Koecklin (2023).

![Rules-of-origin restrictiveness by HS section](output/roo_ri_by_section.png)

## Main results

| | |
|---|---|
| Average score, all HS6 products | **5.06** |
| Strictest sector | Textiles & clothing (7.3) |
| Next | Base metals (6.6), pulp & paper (6.4) |
| Least strict | Animal products (1.4), vegetable products (2.3) |
| Strictest chapters | 73 iron & steel articles (10.0), 47 pulp (9.0), 63 made-up textiles (8.6), 61 and 62 apparel (8.5) |

For comparison, Ayele et al. (2023) report averages of 3.7 to 4.5 for the
UK's agreements with the EU, Japan, Australia and New Zealand.

**Apparel.** Garments (HS 61 and 62) must meet a *yarn-forward* rule:
spinning (or filament extrusion), fabric formation, and cutting and sewing
must all take place in the parties, and cumulation is only allowed between
the parties (Article 3.6). The EU–MERCOSUR agreement text, by contrast, uses
a double-transformation rule for the same chapters (fabric formation plus
making-up), which allows imported yarn.

More charts: [by chapter](output/roo_ri_by_chapter.png) ·
[radar chart](output/roo_ri_radar.png)

## Method

1. **Extract** the 385 rule entries from the Portuguese text of Annex 3-B
   (the PDF has overlapping text in chapters 84–90; affected rules are
   restored and marked `fixed_by_hand`).
2. **Check** against the official English text: all 385 entries line up,
   and the rules agree on thresholds, codes named, rule type, alternatives and
   exceptions in 384 of 385 cases. The exception is Chapter 48 (40% in
   Portuguese, 50% in English), which does not change its score.
3. **Score** each distinct rule (107 in all) and match it to every HS6
   product. The most specific entry wins (subheading > heading > chapter);
   where several rules apply to one product, their scores are averaged.
4. **Aggregate** to chapters and sections as simple averages of HS6 products.

### Scores

| Code | Rule | Score | Source |
|---|---|---|---|
| `WO` | Wholly obtained | 1 | paper |
| `AH` | Any heading (no exception) | 1 | paper |
| `CTSH` | Change of subheading | 3 | paper |
| `CTH` | Change of heading | 6 | paper |
| `CC` | Change of chapter | 9 | paper |
| `CTH_EXC` | Change of heading, with named exceptions | 6.5 | paper (minimum) |
| `CC_EXC` | Change of chapter, with named exceptions | 10 | paper |
| `CTH_ALLOW` | Change of heading, with an allowance | 5 | paper (maximum) |
| `VA:x` | At most x% non-originating value (or weight) | 8.5 − 0.1(x − 15) | paper: 15% = 8.5, 40% = 6, 70% = 3 |
| `SP` | Specific process / specific materials | 6 | paper (baseline) |
| `ORIG` | Named inputs must be originating | 1 | own choice |
| `AH_EXC` | Any heading/chapter except named inputs | 6 | own choice |
| `CTSH_EXC` | Change of subheading, with named exceptions | 3.5 | own choice |
| `TEX:1/2/3` | Textile rules requiring 1, 2 or 3 production stages | 6 / 8 / 9.5 | own choice |

Combining rules, as in the paper:
- **AND** (all requirements must be met): never below 6.
- **OR** (the exporter chooses): the easiest option, minus 1 if the next
  easiest is within 2 points, otherwise minus 0.5; never below 1.

Every coding decision is in
[`data_raw/roo_rule_coding_mercosur_singapore.csv`](data_raw/roo_rule_coding_mercosur_singapore.csv),
one line per rule with a note. The scores are set at the top of
`R/02_score_mercosur_singapore_roo.R`, so alternative assumptions can be
tested by changing one number.

### Limitations

- Tolerance (de minimis) and cumulation are not scored, as in the original
  method. Article 3.4(5) allows 10% tolerance, except for Chapters 50–63.
- The textile stage scores are the author's own sub-scale, not part of the
  original method.
- Scores are ordinal judgements; chapter averages are unweighted.
- 6308 (sets) is not scored: each item follows its own rule.
- For 3808.91 the rule differs between Brazil and the other MERCOSUR members;
  the scores are averaged.

## Repository structure

```
R/
  00_run_all.R                         runs everything below in order
  01_extract_mercosur_singapore_roo.R  PDF (Portuguese) -> table of rules
  01b_add_official_english.R           adds the official English, checks both versions
  02_score_mercosur_singapore_roo.R    scores rules, matches HS6 products, chapter averages
  03_radar_chart_roo.R                 radar chart (as in Ayele et al. 2023)
  04_bar_chart_roo.R                   bar charts by sector and by chapter
data_raw/
  roo_rule_coding_mercosur_singapore.csv   how each rule is coded (edit here)
  README.md                                which source files to download
data_clean/                            extracted rules (Portuguese, English, comparison)
output/                                scores (HS6 and chapter) and charts
```

## How to run

1. Install R (4.2 or later) and RStudio.
2. Clone or download this repository.
3. Download the three source files into `data_raw/` as described in
   [`data_raw/README.md`](data_raw/README.md).
4. Open `mercosur-roo-restrictiveness.Rproj` in RStudio and run:

```r
source("R/00_run_all.R")
```

Missing packages (`pdftools`, `readr`, `ggplot2`) are installed on the first
run. The run should end with `Average index (all HS6 lines): 5.06`.

## Main output files

**`output/roo_ri_hs6_mercosur_singapore.csv`**: one row per HS6 product:
`hs6`, `description`, `score`, `annex_code` (the rule's entry in the annex),
`level_matched`, `n_rules`, `coding`, `rule_en`, `country_specific`.

**`output/roo_ri_chapter_mercosur_singapore.csv`**: `agreement`,
`chapter`, `score`, `n_hs6`.

**`data_clean/mercosur_singapore_roo_annex3B_en.csv`**: the 385 rules
with the official English and Portuguese text, rule-type tags and quality
flags (`check`, `fixed_by_hand`, `pt_en_differ`, …).

## Sources

- MERCOSUR–Singapore Free Trade Agreement, Chapter 3 and Annex 3-B
  (Portuguese and English texts, published on Brazil's Siscomex portal).
- CEPII BACI, HS 2017 product codes (`product_codes_HS17_V202601.csv`).
- Ayele, Y., Gasiorek, M. and Tong Koecklin, M. (2023). Trade Preference
  Utilization Post-Brexit: The Role of Rules of Origin. *World Trade Review*.
  doi:10.1017/S1474745623000228

## Citation

Sharmin, E. (2026). *Rules-of-origin restrictiveness index: MERCOSUR–Singapore
FTA* [Data and R code]. GitHub: https://github.com/sharminelish/mercosur-roo-restrictiveness

## License

Code: MIT (see `LICENSE`). Scores and derived tables: CC BY 4.0.
The agreement texts and CEPII data are not redistributed here; download them
from their sources.

Views expressed are the author's own.
