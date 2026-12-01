# data_raw

Put these files here before running `R/00_run_all.R`. They are not stored in
the repository (see `.gitignore`).

| Save as | What it is | Where to get it |
|---|---|---|
| `Mercosur_singapore_Roo.pdf` (any name starting `Mercosur_singapore_Roo`) | Annex 3-B, product-specific rules, **Portuguese** | Siscomex: [09-anexo-3-b-regras-especificas-de-origem.pdf](https://www.gov.br/siscomex/pt-br/acordos-comerciais/arquivos/2026/acordo-de-livre-comercio-entre-mercosul-e-singapura/textos-em-portugues/09-anexo-3-b-regras-especificas-de-origem.pdf) |
| `Chapter 3 (ROO) - Annex 3-B Product-specific Rules.pdf` (any name starting `Chapter 3` … `Annex 3-B`) | Annex 3-B, **official English** | Siscomex, MERCOSUR–Singapore agreement page, English texts |
| `product_codes_HS17_V202601.csv` | HS 2017 six-digit codes and descriptions | CEPII BACI, HS17 version (the file is inside the BACI download) |

Already in the repository:

| File | What it is |
|---|---|
| `roo_rule_coding_mercosur_singapore.csv` | One line per distinct rule: its code (e.g. `CTH \| VA:50`), a note on the choice, and the rule text in English and Portuguese. Edit this file to change how a rule is scored. |
