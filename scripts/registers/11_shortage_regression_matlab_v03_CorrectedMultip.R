## =================================================================
## 11_shortage_regression_matlab_v03.R
## Line-by-line R translation of regression_v03.m (no changes, no fixes)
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
## Display a fitted model like MATLAB's fitglm
## Including Bonferroni correction (FWER)
show_mdl <- function(mdl, alpha = 0.05) {
  cf <- summary(mdl)$coefficients
  colnames(cf) <- c("Estimate", "SE", "zStat", "pValue")
  
  ## Bonferroni correction, excluding intercept
  idx <- rownames(cf) != "(Intercept)"
  p_adj <- rep(NA_real_, nrow(cf))
  p_adj[idx] <- p.adjust(cf[idx, "pValue"], method = "bonferroni")
  
  cf <- cbind(cf, pBonferroni = p_adj)
  
  cat("Generalized linear regression model:\n")
  cat("    logit(Y) ~",
      paste(attr(terms(mdl), "term.labels"), collapse = " + "), "\n")
  cat("    Distribution = Binomial\n\nEstimated Coefficients:\n")
  
  print(cf, digits = 5)
  
  cat(sprintf("\nBonferroni correction: %d tests, FWER = %.2f\n",
              sum(idx), alpha))
  if (sum(idx) > 0) {
    cat(sprintf("Corrected significance threshold: %.5g\n",
                alpha / sum(idx)))
  }
  
  chi2 <- mdl$null.deviance - mdl$deviance
  
  cat(sprintf("\n%d observations, %d error degrees of freedom\nDispersion: 1\n",
              nobs(mdl), mdl$df.residual))
  
  cat(sprintf("Chi^2-statistic vs. constant model: %.3g, p-value = %.3g\n\n",
              chi2, pchisq(chi2, mdl$df.null - mdl$df.residual,
                           lower.tail = FALSE)))
}

## Vanilla logistic regression on all data
cat("===== BOTH LISTS ====================================================\n")
mdl <- glm(Y ~ ., data = data, family = binomial())
show_mdl(mdl)

## Logistic regression, only on EU list drugs with WHO dummy
data_eu <- data[data$EU_list, ]
cat("===== EU LIST =======================================================\n")
mdl <- glm(Y ~ ., data = data_eu, family = binomial())
show_mdl(mdl)

## Logistic regression, only on WHO list drugs with EU dummy
data_who <- data[data$WHO_list, ]
cat("===== WHO LIST ======================================================\n")
mdl <- glm(Y ~ ., data = data_who, family = binomial())
show_mdl(mdl)