## =================================================================
## 12_shortage_regression_bonferroni_v03.R
## Same code as 11_shortage_regression_matlab_v03.R (line-by-line R
## translation of regression_v03.m), plus
##   - a Bonferroni correction: within each model, every Wald p-value
##     (intercept excluded) is multiplied by the number of predictors m
##     in that model, capped at 1;
##   - LaTeX tables for the paper, with stars from the Bonferroni p-values:
##       Table 3  tab:shortage_regional_v3        V3; EU list, WHO EML, either list
##       Table S2 tab:si_shortage_regional        V1/V2/V3; EU, WHO, both lists
##       Table S3 tab:si_shortage_pooled_ireland  Ireland V1/V2/V3, pooled China + India
## Odds ratios and Wald 95% CIs are not changed by the correction.
## The tables are printed to the console and written to Results/.
## =================================================================

## clear working memory and load data
rm(list = ls())

library(readr)
library(dplyr)
library(stringr)
library(jsonlite)

A              <- read_csv("Data/manufacturer_registers_combined.csv", show_col_types = FALSE,
                           col_types = cols(.default = col_guess(),
                                            manufacturer_step = col_double()))
short_de       <- read_delim("Data/LEMeldungen_2026-09-09-13-30-43.csv", delim = ";",
                             locale = locale(encoding = "ISO-8859-1"),
                             col_types = cols(.default = col_character()),
                             show_col_types = FALSE)
short_eu       <- read_json("Data/Medicines_output_shortages_en.json")
short_eu_atc   <- read_csv("Data/ema_shortages_atc_crosswalk.csv", show_col_types = FALSE)
A$manufacturer_step[A$source == "cep"] <- 1
A_all          <- A   # all sources, for the V1/V2/Irish versions below
company_lookup <- read_csv("Data/company_lookup.csv", show_col_types = FALSE,
                           col_types = cols(.default = col_character()))

## -----------------------------------------------------------------
## the model works a bit better now if we include gmdp, though it doesn't
## changes much if we drop gmdp.
A <- A[A$source %in% c("cep", "germany", "ema", "gmdp"), ]
I <- match(A$mfr_company, company_lookup$raw)
if (any(is.na(I)))   # MATLAB stops here too: index 0 from ismember is invalid
  stop("Index in position 1 is invalid: ", sum(is.na(I)),
       " mfr_company values are not in company_lookup.csv", call. = FALSE)
A$mfr_company_standardized <- company_lookup$standardized[I]

## -----------------------------------------------------------------
## prepare data
atc  <- sort(unique(A$atc_code))
ind1 <- A$manufacturer_step == 1 | is.na(A$manufacturer_step)  # CEP is per definition API manufacturers --> all CEP entries are step 1
## ind2 <- A$manufacturer_step == 2

## strfind(x.mfr_region, 'China') etc.: number of rows whose region contains the text
n_match <- function(region, pattern) sum(str_detect(region, fixed(pattern)), na.rm = TRUE)

## unique(x) on a table: drop rows identical in every column. MATLAB's
## unique treats NaN as distinct, so rows with a missing manufacturer_step
## (the only numeric column) are never dropped.
unique_rows <- function(x) {
  dup <- duplicated(x)
  dup[is.na(x$manufacturer_step)] <- FALSE
  x[!dup, ]
}

## columns are created in this order in MATLAB; a value not filled stays 0
data <- data.frame(
  EU_list = logical(length(atc)), WHO_list = logical(length(atc)),
  Antiinfective = logical(length(atc)), Antineoplastic = logical(length(atc)),
  Metabolic = logical(length(atc)), Cardiovascular = logical(length(atc)),
  China_Share = 0, India_Share = 0, NorthAm_Share = 0, OtherAsia_Share = 0,
  NonEU_Europe_Share = 0, RoW_Share = 0,
  n_countries = 0, n_regions = 0, n_entries = 0
)

rows_by_code <- split(seq_len(nrow(A)), A$atc_code)

for (i in seq_along(atc)) {
  ## x = A((ind.*ind1)>0,:);
  x <- A[rows_by_code[[atc[i]]], ]

  x <- unique_rows(x)
  n <- nrow(x)
  if (n > 0) {
    data$EU_list[i]            <- as.character(x$on_eu_list[1]) %in% "TRUE"   # dummy for drug being on EU list
    data$WHO_list[i]           <- as.character(x$on_who_eml[1]) %in% "TRUE"   # dummy for drug being on WHO list
    data$Antiinfective[i]      <- x$level1_code[1] %in% "J"                   # dummy for antiinfectives
    data$Antineoplastic[i]     <- x$level1_code[1] %in% "L"                   # dummy for antineoplastic
    data$Metabolic[i]          <- x$level1_code[1] %in% "A"                   # dummy for metabolic
    data$Cardiovascular[i]     <- x$level1_code[1] %in% "C"                   # dummy for cardiovascular drugs
    data$China_Share[i]        <- n_match(x$mfr_region, "China") / n
    data$India_Share[i]        <- n_match(x$mfr_region, "India") / n
    data$NorthAm_Share[i]      <- n_match(x$mfr_region, "North America") / n
    data$OtherAsia_Share[i]    <- n_match(x$mfr_region, "Other Asia & Oceania") / n
    data$NonEU_Europe_Share[i] <- n_match(x$mfr_region, "Non-EU Europe") / n
    data$RoW_Share[i]          <- n_match(x$mfr_region, "Rest of world") / n
    data$n_countries[i]        <- length(unique(x$mfr_country))  # log(1+numel(unique(x.mfr_country)));  log country count
    data$n_regions[i]          <- length(unique(x$mfr_region))   # total region count
    data$n_entries[i]          <- log(n + 1)
  } else {
    data$n_countries[i] <- 0
  }
}

## -----------------------------------------------------------------
## shortage data. We will only use German data.
## removes shortages because of increased demand --> focus on supply-side problems
ind <- !stringi::stri_cmp_eq(coalesce(short_de$Grund, ""), "Erh\u00f6hte Nachfrage")
short_de_prod <- short_de[ind, ]
atc_col <- grep("^atc.?code$", names(short_de), ignore.case = TRUE, value = TRUE)[1]  # MATLAB: AtcCode

## contains(short_de_prod.AtcCode, atc{i}): the code appears anywhere in the field
contains_any <- function(field, code) any(str_detect(field, fixed(code)), na.rm = TRUE)

y_de <- numeric(length(atc))
for (i in seq_along(atc)) {
  if (contains_any(short_de_prod[[atc_col]], atc[i])) y_de[i] <- 1
}

## prepare EU shortages, won't be used.
y_eu <- numeric(length(atc))
for (i in seq_along(atc)) {
  if (contains_any(as.character(short_eu_atc$atc_code), atc[i])) y_eu[i] <- 1
}
y <- pmax(y_de, y_eu)
data$Y <- y_de   # take German supply-driven shortages.
data <- data[data$n_countries != 0, ]

## -----------------------------------------------------------------
## display a fitted model like MATLAB's fitglm, plus Bonferroni p-values
show_mdl <- function(mdl) {
  cf <- summary(mdl)$coefficients
  colnames(cf) <- c("Estimate", "SE", "tStat", "pValue")
  keep <- rownames(cf) != "(Intercept)"
  pBonf <- rep(NA_real_, nrow(cf))
  pBonf[keep] <- pmin(1, cf[keep, "pValue"] * sum(keep))   # Bonferroni within this model
  cf <- cbind(cf, pBonf = pBonf)
  cat("Generalized linear regression model:\n")
  cat("    logit(Y) ~", paste(attr(terms(mdl), "term.labels"), collapse = " + "), "\n")
  cat("    Distribution = Binomial\n\nEstimated Coefficients:\n")
  print(cf, digits = 5)
  chi2 <- mdl$null.deviance - mdl$deviance
  cat(sprintf("\n%d observations, %d error degrees of freedom\nDispersion: 1\n",
              nobs(mdl), mdl$df.residual))
  cat(sprintf("Bonferroni: %d tests in this model\n", sum(keep)))
  cat(sprintf("Chi^2-statistic vs. constant model: %.3g, p-value = %.3g\n\n",
              chi2, pchisq(chi2, mdl$df.null - mdl$df.residual, lower.tail = FALSE)))
}

## vanilla logistic regression on all data.
cat("===== BOTH LISTS ======================================================\n")
mdl <- glm(Y ~ ., data = data, family = binomial())
show_mdl(mdl)

## logistic regression, only on EU list drugs with WHO dummy
data_eu <- data[data$EU_list, ]
cat("===== EU LIST ======================================================\n")
mdl <- glm(Y ~ ., data = data_eu, family = binomial())
show_mdl(mdl)

## logistic regression, only on WHO list drugs with EU dummy
data_who <- data[data$WHO_list, ]
cat("===== WHO LIST ======================================================\n")
mdl <- glm(Y ~ ., data = data_who, family = binomial())
show_mdl(mdl)

## =================================================================
## Models for all tables, with the same per-code steps as above
## =================================================================

## the loop above, as a function of the sources used
build_data <- function(sources) {
  A   <- A_all[A_all$source %in% sources, ]
  atc <- sort(unique(A$atc_code))
  rows_by_code <- split(seq_len(nrow(A)), A$atc_code)
  d <- do.call(rbind, lapply(atc, function(code) {
    x <- unique_rows(A[rows_by_code[[code]], ])
    n <- nrow(x)
    data.frame(
      EU_list            = as.character(x$on_eu_list[1]) %in% "TRUE",
      WHO_list           = as.character(x$on_who_eml[1]) %in% "TRUE",
      Antiinfective      = x$level1_code[1] %in% "J",
      Antineoplastic     = x$level1_code[1] %in% "L",
      Metabolic          = x$level1_code[1] %in% "A",
      Cardiovascular     = x$level1_code[1] %in% "C",
      China_Share        = n_match(x$mfr_region, "China") / n,
      India_Share        = n_match(x$mfr_region, "India") / n,
      NorthAm_Share      = n_match(x$mfr_region, "North America") / n,
      OtherAsia_Share    = n_match(x$mfr_region, "Other Asia & Oceania") / n,
      NonEU_Europe_Share = n_match(x$mfr_region, "Non-EU Europe") / n,
      RoW_Share          = n_match(x$mfr_region, "Rest of world") / n,
      n_countries        = length(unique(x$mfr_country)),
      n_regions          = length(unique(x$mfr_region)),
      n_entries          = log(n + 1))
  }))
  d$Y <- vapply(atc, function(code) if (contains_any(short_de_prod[[atc_col]], code)) 1 else 0, numeric(1))
  d[d$n_countries != 0, ]
}

## safety check: V3 rebuilt by the function must equal the data used above
chk <- build_data(c("cep", "germany", "ema", "gmdp")); rownames(chk) <- NULL
d0  <- data; rownames(d0) <- NULL
if (!isTRUE(all.equal(chk, d0, check.attributes = FALSE)))
  stop("build_data() does not reproduce the data of the main models", call. = FALSE)

regional_terms <- c("China_Share", "India_Share", "OtherAsia_Share", "NorthAm_Share",
                    "NonEU_Europe_Share", "RoW_Share")
other_terms    <- c("n_countries", "n_regions", "n_entries",
                    "Antiinfective", "Antineoplastic", "Metabolic", "Cardiovascular",
                    "EU_list", "WHO_list")

auc <- function(prob, y) {                 # in-sample AUC (Mann-Whitney)
  r  <- rank(prob)
  n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

## Fit one model. spec "regional": six regional shares (as above);
## spec "pooled": one combined China + India share instead.
## A predictor that is constant in the sample is left out (in glm(Y ~ .)
## it would get an NA coefficient), so the estimates equal those above.
fit_one <- function(d, spec) {
  if (spec == "pooled") d$ChinaIndia_Share <- d$China_Share + d$India_Share
  trm <- c(if (spec == "regional") regional_terms else "ChinaIndia_Share", other_terms)
  trm <- trm[vapply(trm, function(t) length(unique(d[[t]])) > 1, logical(1))]
  m   <- glm(reformulate(trm, "Y"), data = d, family = binomial())
  cf  <- summary(m)$coefficients
  est <- setdiff(rownames(cf), "(Intercept)")
  sc  <- ifelse(grepl("_Share$", est), 0.1, 1)          # shares per +10 percentage points
  b   <- cf[est, 1] * sc
  se  <- cf[est, 2] * sc
  z   <- qnorm(0.975)
  OR  <- exp(b); lo <- exp(b - z * se); hi <- exp(b + z * se)
  data.frame(term = sub("TRUE$", "", est), OR = OR, lo = lo, hi = hi,
             p = cf[est, 4],
             p_bonf = pmin(1, cf[est, 4] * length(est)),   # Bonferroni within this model
             m_tests = length(est),
             ## (quasi-)separation: odds ratio or CI runs off to 0 / infinity
             unstable = !m$converged | OR < 1e-3 | OR > 1e3 | hi / lo > 1e4,
             n_codes = nrow(d), n_shortage = sum(d$Y), n_pred = length(est),
             auc = auc(fitted(m), d$Y), r2 = 1 - m$deviance / m$null.deviance,
             row.names = NULL)
}

samples <- list(
  "EU Union list of critical medicines"   = function(d) d[d$EU_list, ],
  "WHO Model List of Essential Medicines" = function(d) d[d$WHO_list, ],
  "On both lists (EU $\\cap$ WHO)"        = function(d) d[d$EU_list & d$WHO_list, ],
  "Either list"                           = function(d) d)

versions_de <- list(V1 = "germany", V2 = c("germany", "ema"),
                    V3 = c("germany", "ema", "cep", "gmdp"))
versions_ie <- list(V1 = "ireland", V2 = c("ireland", "ema"),
                    V3 = c("ireland", "ema", "cep", "gmdp"))

run_models <- function(versions, sample_names, spec, tab) {
  do.call(rbind, lapply(names(versions), function(v) {
    dv <- build_data(versions[[v]])
    do.call(rbind, lapply(sample_names, function(s)
      cbind(table = tab, version = v, sample = s, spec = spec,
            fit_one(samples[[s]](dv), spec))))
  }))
}

si_samples <- names(samples)[1:3]
res <- rbind(
  run_models(versions_de["V3"], names(samples)[c(1, 2, 4)], "regional", "Table 3"),
  run_models(versions_de, si_samples, "regional", "Table S2"),
  run_models(versions_ie, si_samples, "pooled",   "Table S3"))

## =================================================================
## LaTeX tables
## =================================================================
fmt <- function(x) ifelse(x < 0.001, "<0.001",
                   ifelse(x < 0.1, formatC(x, format = "f", digits = 3),
                   ifelse(x < 100, formatC(x, format = "f", digits = 2),
                                   formatC(x, format = "f", digits = 0))))
stars <- function(p) ifelse(p < 0.001, "^{***}", ifelse(p < 0.01, "^{**}",
                     ifelse(p < 0.05, "^{*}", "")))

labels <- c(
  China_Share = "China", India_Share = "India", OtherAsia_Share = "Other Asia \\& Oceania",
  NorthAm_Share = "North America", NonEU_Europe_Share = "Non-EU Europe", RoW_Share = "Rest of world",
  ChinaIndia_Share = "Share China + India (per +10 pp)",
  n_countries = "N countries", n_regions = "N regions", n_entries = "log(1 + N entries)",
  Antiinfective = "Anti-infectives (J)", Antineoplastic = "Antineoplastic \\& immunomod.\\ (L)",
  Metabolic = "Alimentary tract \\& metabolism (A)", Cardiovascular = "Cardiovascular (C)",
  EU_list = "On EU Union list", WHO_list = "On WHO EML")

cell_of <- function(r) {
  if (nrow(r) == 0) return("--")
  if (r$unstable) return("n.e.$^{\\dagger}$")
  sprintf("$%s\\ (%s\\text{--}%s)%s$", fmt(r$OR), fmt(r$lo), fmt(r$hi), stars(r$p_bonf))
}

## one row; cols = list of data frames (one per column)
row_line <- function(cols, term, indent, label = labels[[term]]) {
  cells <- vapply(cols, function(rs) cell_of(rs[rs$term == term, ]), "")
  sprintf("%s%s & %s \\\\", indent, label, paste(cells, collapse = " & "))
}
fit_lines <- function(cols, indent) {
  mi <- do.call(rbind, lapply(cols, function(rs) rs[1, ]))
  c(sprintf("%s\\textit{Codes (shortages)} & %s \\\\", indent,
            paste(sprintf("%d (%d)", mi$n_codes, mi$n_shortage), collapse = " & ")),
    sprintf("%s\\textit{AUC / McFadden $R^2$} & %s \\\\", indent,
            paste(sprintf("%.2f / %.2f", mi$auc, mi$r2), collapse = " & ")),
    sprintf("%s\\textit{Shortages per predictor} & %s \\\\", indent,
            paste(sprintf("%.1f", mi$n_shortage / mi$n_pred), collapse = " & ")))
}

## caption text on the correction; ms = number of tests per model in the table
bonf_caption <- function(ms) {
  r <- range(ms)
  m <- if (r[1] == r[2]) sprintf("$m = %d$", r[1]) else sprintf("$m = %d$--$%d$", r[1], r[2])
  paste0("Odds ratios with Wald 95\\% confidence intervals. P-values are Bonferroni-corrected ",
         "within each model: each Wald p-value is multiplied by the number of predictors in the model (",
         m, " in this table) and capped at 1; stars refer to the corrected p-values. ",
         "Confidence intervals are not adjusted.")
}
star_note <- "$^{*}p<0.05$, $^{**}p<0.01$, $^{***}p<0.001$ (Bonferroni-corrected p-values)."
ne_note   <- "$^{\\dagger}$n.e.: not estimable (quasi-complete separation)."

## ---- Table 3 ----------------------------------------------------------
make_table3 <- function() {
  rs   <- res[res$table == "Table 3", ]
  cols <- lapply(names(samples)[c(1, 2, 4)], function(s) rs[rs$sample == s, ])
  lab3 <- labels; lab3[["n_entries"]] <- "log(1 + N manufacturer entries)"
  rl   <- function(t) row_line(cols, t, "\\quad ", lab3[[t]])
  any_ne <- any(rs$unstable)
  c("\\begin{table}[htbp]", "\\centering", "\\footnotesize",
    paste0("\\caption{Shortage status and the regional distribution and breadth of the manufacturing base: ",
           "logistic regression with Bonferroni-corrected p-values. Shortage status from the BfArM register ",
           "(reports attributed to increased demand excluded), for the EU Union list of critical medicines, ",
           "the WHO Model List of Essential Medicines and all codes on either list. Manufacturer data: Germany's national register + EPAR authorisations + ",
           "CEP certificate holders + EudraGMDP-certified API sites, all disclosed manufacturing sites. ",
           "Regional shares are the share of a code's manufacturer entries located in each region, per ",
           "10 percentage-point increase, with the EU/EEA as reference. ", bonf_caption(rs$m_tests), "}"),
    "\\label{tab:shortage_regional_v3}",
    "\\begin{tabular}{@{}llll@{}}", "\\toprule",
    " & EU Union list & WHO EML & Either list \\\\", "\\midrule",
    "\\textit{Share of manufacturers in (per +10 pp):} & & & \\\\",
    vapply(regional_terms, rl, ""),
    "\\textit{Breadth of manufacturing base:} & & & \\\\",
    vapply(c("n_countries", "n_regions", "n_entries"), rl, ""),
    "\\textit{ATC chapter (ref.\\ all other chapters):} & & & \\\\",
    vapply(c("Antiinfective", "Antineoplastic", "Metabolic", "Cardiovascular"), rl, ""),
    "\\textit{List membership:} & & & \\\\",
    vapply(c("EU_list", "WHO_list"), rl, ""),
    "\\midrule", fit_lines(cols, ""), "\\bottomrule",
    sprintf("\\multicolumn{4}{p{0.95\\linewidth}}{\\footnotesize %s} \\\\",
            paste(star_note, "Rest of world: Latin America and Africa.",
                  "--: not included (constant within the sample).",
                  if (any_ne) ne_note,
                  "Either list: all ATC codes on the EU Union list or the WHO EML.")),
    "\\end{tabular}", "\\end{table}")
}

## ---- Tables S2 and S3 (V1 / V2 / V3 columns) -------------------------
make_si_table <- function(tab, spec, base, caption, label, footnote) {
  rs_all <- res[res$table == tab, ]
  header <- sprintf(" & \\shortstack[l]{V1:\\\\%s} & \\shortstack[l]{V2: %s\\\\+ EPAR} & \\shortstack[l]{V3: %s + EPAR\\\\+ CEP + EudraGMDP} \\\\",
                    base, base, base)
  lines <- c("\\begin{table}[htbp]", "\\centering", "\\scriptsize",
             sprintf("\\caption{%s}", caption), sprintf("\\label{%s}", label),
             "\\setlength{\\tabcolsep}{4pt}", "\\begin{tabular}{llll}", "\\toprule",
             header, "\\midrule")
  for (s in si_samples) {
    rs   <- rs_all[rs_all$sample == s, ]
    cols <- lapply(c("V1", "V2", "V3"), function(v) rs[rs$version == v, ])
    rl   <- function(t, ind = "\\qquad ") row_line(cols, t, ind)
    lines <- c(lines, sprintf("\\multicolumn{4}{l}{\\textbf{%s}} \\\\", s))
    if (spec == "regional") {
      lines <- c(lines, "\\quad \\textit{Share of manufacturers in (per +10 pp):} & & & \\\\",
                 vapply(regional_terms, rl, ""))
    } else {
      lines <- c(lines, rl("ChinaIndia_Share", "\\quad "))
    }
    lines <- c(lines,
               "\\quad \\textit{Breadth of manufacturing base:} & & & \\\\",
               vapply(c("n_countries", "n_regions", "n_entries"), rl, ""),
               "\\quad \\textit{ATC chapter (ref.\\ all other chapters):} & & & \\\\",
               vapply(c("Antiinfective", "Antineoplastic", "Metabolic", "Cardiovascular"), rl, ""))
    if (s != si_samples[3])
      lines <- c(lines, rl(if (s == si_samples[1]) "WHO_list" else "EU_list", "\\quad "))
    lines <- c(lines, fit_lines(cols, "\\quad "))
    if (s != si_samples[3]) lines <- c(lines, "\\addlinespace")
  }
  c(lines, "\\bottomrule",
    sprintf("\\multicolumn{4}{p{0.95\\linewidth}}{\\footnotesize %s} \\\\", footnote),
    "\\end{tabular}", "\\end{table}")
}

base_caption <- paste(
  "Logistic regression of shortage status (BfArM register; reports attributed to increased demand excluded)",
  "on the share of manufacturer entries per region (reference: EU/EEA),",
  "the breadth of the manufacturing base (number of countries, number of regions, log number of",
  "manufacturer entries), four ATC-chapter indicators and list membership, using all disclosed manufacturing sites.",
  "V1: Germany's national register; V2: Germany + EPAR authorisations; V3: Germany + EPAR authorisations",
  "+ CEP certificate holders + EudraGMDP-certified API sites (main-text model).",
  "Shares per 10 percentage-point increase.", bonf_caption(res$m_tests[res$table == "Table S2"]))

tex <- list(
  table3_shortage_regional_v3_bonferroni = make_table3(),
  tableS2_si_shortage_regional_bonferroni = make_si_table(
    "Table S2", "regional", "Germany",
    paste("Regional model for all critical-medicine lists and manufacturer datasets,",
          "with Bonferroni-corrected p-values.", base_caption),
    "tab:si_shortage_regional",
    paste(star_note, "Reference region: EU/EEA. Rest of world: Latin America and Africa.", ne_note)),
  tableS3_si_shortage_pooled_ireland_bonferroni = make_si_table(
    "Table S3", "pooled", "Ireland",
    paste("Pooled shortage model with the Irish HPRA register as base register instead of the German one",
          "(additional use case), with Bonferroni-corrected p-values. Logistic regression of shortage status (German BfArM register; reports",
          "attributed to increased demand excluded) on the combined share of manufacturer entries in China and India,",
          "the breadth of the manufacturing base, four ATC-chapter indicators and list membership,",
          "otherwise as in Table~\\ref{tab:si_shortage_regional}.",
          "V1: Ireland; V2: Ireland + EPAR authorisations; V3: Ireland + EPAR authorisations + CEP certificate holders",
          "+ EudraGMDP-certified API sites. Shares per 10 percentage-point increase.",
          bonf_caption(res$m_tests[res$table == "Table S3"])),
    "tab:si_shortage_pooled_ireland",
    paste(star_note, "--: not estimable, no manufacturer in China or India in the data.", ne_note)))

## =================================================================
## Output
## =================================================================
dir.create("Results", showWarnings = FALSE)
for (nm in names(tex)) {
  cat("\n%% =====", nm, "=====\n")
  writeLines(tex[[nm]])
  writeLines(tex[[nm]], file.path("Results", paste0(nm, ".tex")))
}

## all estimates with raw and Bonferroni p-values
out <- res
out$sample <- sub(" \\(EU \\$\\\\cap\\$ WHO\\)", " (EU and WHO)", out$sample)
write_csv(out, "Results/shortage_models_bonferroni.csv")

## raw vs Bonferroni p for the China / India terms, for updating the text
cat("\n===== China / India: raw and Bonferroni-adjusted p ======================\n")
key <- out[out$term %in% c("China_Share", "India_Share", "ChinaIndia_Share"), ]
key$sample <- substr(key$sample, 1, 12)
print(data.frame(key[, c("table", "version", "sample", "term")],
                 OR = round(key$OR, 2), p = signif(key$p, 2), m = key$m_tests,
                 p_bonf = signif(key$p_bonf, 2)), row.names = FALSE)
cat("\nWritten to Results/:", paste0(names(tex), ".tex"), "shortage_models_bonferroni.csv\n", sep = "\n  ")
