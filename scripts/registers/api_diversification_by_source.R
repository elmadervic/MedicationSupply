# ---------------------------------------------------------------
# API-producer diversification plot, one per source, computed from
# Data/manufacturer_registers_combined.csv (built by 01_combine_sources.R):
#   x = number of distinct producer sites for the substance (ATC code)
#   y = share of those sites located in China + India (%)
# Points are coloured on a gradient by their China + India share (blue =
# low, red = high). Substances above the threshold share are the ones that
# can get a name; only the MAX_LABELS of them with the most sites are
# named (see the options below).
# Substances that are on both lists (EU Union list and WHO EML) are drawn
# as triangles, the others as circles (not in the overlap plots, where
# every substance is on both lists).
#
# Step handling: for sources with step data (Germany, EPAR, GMDP), per
# ATC code, step-1 (API) records are used if the code has any; step-2
# only as a fallback for codes with no step-1 data (same rule as the
# HHI analysis). CEP and Ireland have no step field, so all their
# records are used -- read those two plots with that caveat.
#
# Substances are grouped by ATC code and labelled with the `substance`
# column of the combined file (falls back to the ATC code if missing).
# A site is one manufacturer (name compared ignoring case and punctuation)
# in one country, in every source.
#
# Outputs (Results/<LIST> folder, file names end in _<LIST>, e.g. _WHO), one PNG per source, Ireland included as its own file:
#   api_diversification_Germany.png (+ .pdf), _EPAR, _GMDP, _CEP, _Ireland
#
# Requires: install.packages(c("dplyr","ggplot2","stringr","ggrepel"))
# ---------------------------------------------------------------
library(dplyr)
library(ggplot2)
library(stringr)
library(ggrepel)

## ---- which list -------------------------------------------------------
## "EU" = EU Union list, "WHO" = WHO EML, "overlap" = on both lists.
## run_all_lists.R sets LIST and runs this script once per list.
if (!exists("LIST")) LIST <- "EU"
DATA_DIR <- "Data"
OUT_DIR  <- file.path("Results", LIST)          # outputs go to Results/EU, /WHO, /overlap
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

## output file name with the list added: out_file("plot.png") -> Results/WHO/plot_WHO.png
out_file <- function(name) file.path(OUT_DIR, sub("(\\.[A-Za-z]+)$", paste0("_", LIST, "\\1"), name))

keep_list <- function(df) {
  switch(LIST,
         EU      = dplyr::filter(df, on_eu_list),
         WHO     = dplyr::filter(df, on_who_eml),
         overlap = dplyr::filter(df, on_eu_list, on_who_eml),
         stop('LIST must be "EU", "WHO" or "overlap"'))
}
cat("List:", LIST, "-> outputs in", OUT_DIR, "\n")
## ---- plot options ------------------------------------------------------
HIGHLIGHT_THRESHOLD <- 65   # substances above this China + India share (%) can be named
MAX_LABELS          <- 25   # at most this many of them get a name,
# ranked by number of sites (most first): a high
# share across many sites is named before a 100%
# share from one or two sites. Inf = name all.
MAX_SITES_TO_HIGHLIGHT <- Inf  # substances with more sites than this are never
# named (the earlier version capped this at 30, which
# hid Clopidogrel and Esomeprazole in the Germany data)
## colour gradient for the China + India share, evenly spaced from 0% to 100%
GRADIENT_COLOURS    <- c("#3F6E9A", "#8DB3D3", "#EBC45A", "#E0803A", "#B33018")

## text and symbol sizes (raise or lower these together to rescale the plot)
BASE_TEXT_SIZE      <- 24   # axis titles and tick labels (pt)
LEGEND_TEXT_SIZE    <- 26   # legend entries and colour-bar title (pt)
LABEL_TEXT_SIZE     <- 6.5 # substance names (ggplot size units, ~ 18 pt)
POINT_SIZE          <- 5    # points in the plot
LEGEND_POINT_SIZE   <- 10   # symbols in the shape legend

MIN_SITES_TO_NAME   <- 2    # substances with fewer sites stay unnamed
# (with 1-2 sites the share can only be 0, 50 or
# 100%, and many substances pile up on one point)

main_sources  <- c("Germany", "EPAR", "GMDP", "CEP")
all_sources   <- c(main_sources, "Ireland")

# named-vector lookup instead of recode(), which car::recode masks
source_map <- c(ema = "EPAR", germany = "Germany", gmdp = "GMDP",
                cep = "CEP", ireland = "Ireland")

data <- read.csv(file.path(DATA_DIR, "manufacturer_registers_combined.csv"),
                 stringsAsFactors = FALSE) %>%
  keep_list() %>%
  mutate(
    source      = unname(source_map[str_to_lower(source)]),
    mfr_company = str_squish(mfr_company),
    mfr_country = str_squish(mfr_country),
    substance   = coalesce(na_if(str_squish(substance), ""), atc_code)
  ) %>%
  filter(!is.na(atc_code), atc_code != "",
         !is.na(mfr_company), mfr_company != "",
         !is.na(mfr_country), mfr_country != "")

# ---- step-1 priority (CEP and Ireland have no step field: keep all) ----
stepless_sources <- c("CEP", "Ireland")

priority <- data %>%
  group_by(source, atc_code) %>%
  mutate(has_step1 = any(manufacturer_step == 1, na.rm = TRUE)) %>%
  ungroup() %>%
  filter(
    source %in% stepless_sources |
      ( has_step1 & manufacturer_step %in% 1) |
      (!has_step1 & manufacturer_step %in% 2)
  ) %>%
  ## name variants such as "COSMA S.P.A." / "Cosma S.p.A." count as one site
  transmute(source, atc_code, substance,
            site_id = str_squish(str_to_lower(str_replace_all(mfr_company, "[[:punct:]]", " "))),
            country = mfr_country,
            on_both = on_eu_list & on_who_eml)

mark_both  <- LIST != "overlap"   # in the overlap plots every substance is on both

# ---------------------------------------------------------------
# Plot helper
# ---------------------------------------------------------------
make_diversification_plot <- function(df, highlight_threshold = HIGHLIGHT_THRESHOLD,
                                      max_labels = MAX_LABELS,
                                      min_sites_to_plot = 1) {
  
  summary_df <- df %>%
    ## a site = one company in one country, so the share and the count use the same units
    distinct(atc_code, substance, site_id, country, on_both) %>%
    group_by(atc_code) %>%
    summarise(
      substance       = first(substance),
      n_sites         = n(),
      pct_china_india = 100 * mean(country %in% c("China", "India")),
      on_both         = any(on_both, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    filter(n_sites >= min_sites_to_plot) %>%
    mutate(
      highlight       = pct_china_india > highlight_threshold & n_sites <= MAX_SITES_TO_HIGHLIGHT,
      substance_label = str_trunc(substance, 25, ellipsis = "..."),
      list_group      = factor(if_else(on_both, "both", "one"), levels = c("one", "both"))
    )
  
  ## the substances above the threshold that get a name: most sites first, then highest share
  label_df <- summary_df %>%
    filter(highlight, n_sites >= MIN_SITES_TO_NAME) %>%
    arrange(desc(n_sites), desc(pct_china_india), substance) %>%
    slice_head(n = max_labels)
  
  ## room above 100% only as needed for the names of the substances near the top
  n_top <- sum(label_df$pct_china_india >= 90)
  y_top <- 102 + min(18, 3 * n_top)
  
  shape_values <- c(one = 16, both = 17)
  shape_labels <- c(one = paste(c(EU = "Critical", WHO = "Essential", overlap = "")[LIST], "only"),
                    both = "Critical and essential")
  
  p <- ggplot(summary_df, aes(x = n_sites, y = pct_china_india)) +
    geom_hline(yintercept = highlight_threshold, linetype = "dotted", color = "grey50",
               linewidth = 0.8) +
    geom_point(aes(color = pct_china_india, shape = if (mark_both) list_group else NULL),
               size = POINT_SIZE, alpha = 0.9) +
    geom_text_repel(
      data = label_df,
      aes(label = substance_label),
      size = LABEL_TEXT_SIZE, max.overlaps = Inf, segment.size = 0.5, segment.color = "grey50",
      min.segment.length = 0, box.padding = 0.5, point.padding = 0.3,
      ylim = c(highlight_threshold - 10, NA),   # keep names in the upper band, off the low points
      force = 6, force_pull = 0.3, max.iter = 1e6, max.time = 20, seed = 1
    ) +
    scale_y_continuous(breaks = seq(0, 100, 25), limits = c(-2, y_top),
                       expand = expansion(mult = c(0.02, 0))) +
    scale_color_gradientn(
      colours = GRADIENT_COLOURS, limits = c(0, 100), breaks = seq(0, 100, 25),
      name = "China + India share (%)",
      guide = guide_colourbar(barwidth = unit(16, "lines"), barheight = unit(1.2, "lines"),
                              title.position = "top", order = 2)
    ) +
    labs(
      x = "Number of distinct API-producer sites", #  (→ more diversified)
      y = "Share of sites in China + India (%)\n", # (↑ more dependent)
      shape = NULL
    ) +
    theme_minimal(base_size = BASE_TEXT_SIZE) +
    theme(panel.grid.minor = element_blank(),
          plot.background = element_rect(fill = "white", colour = NA),
          plot.margin     = margin(5, 20, 10, 10),
          legend.position = "top", legend.justification = "left",
          axis.title.x    = element_text(margin = margin(t = 12)),
          axis.title.y    = element_text(margin = margin(r = 12)),
          legend.text     = element_text(size = LEGEND_TEXT_SIZE),
          legend.title    = element_text(size = LEGEND_TEXT_SIZE),
          legend.key.size = unit(2.4, "lines"),
          legend.spacing.x = unit(0.6, "cm"),
          ## no gap between the legend row and the plot panel
          legend.margin     = margin(0, 0, 0, 0),
          legend.box.margin = margin(0, 0, 0, 0),
          legend.box.spacing = unit(0, "pt"))
  
  if (mark_both)
    p <- p + scale_shape_manual(
      values = shape_values, labels = shape_labels, drop = FALSE,
      ## larger, fully opaque, neutral grey symbols in the legend only
      guide = guide_legend(override.aes = list(size = LEGEND_POINT_SIZE, alpha = 1,
                                               colour = "grey30"),
                           order = 1,
                           byrow = TRUE)
    )
  p
}

# ---------------------------------------------------------------
# One plot per source, each saved separately (Ireland included)
# ---------------------------------------------------------------
# cairo_pdf draws the arrow characters in the axis titles; the default
# pdf() device replaces them with dots
pdf_device <- if (capabilities("cairo")) cairo_pdf else "pdf"

plots <- list()
for (src in all_sources) {
  plots[[src]] <- make_diversification_plot(filter(priority, source == src))
  ggsave(out_file(paste0("api_diversification_", src, ".png")),
         plots[[src]], width = 14, height = 9, dpi = 300, bg = "white")
}



ggsave(
  out_file("api_diversification_Germany.pdf"),
  plots[["Germany"]],
  width = 14,
  height = 9,
  device = grDevices::pdf,
  bg = "white",
  useDingbats = FALSE
)
