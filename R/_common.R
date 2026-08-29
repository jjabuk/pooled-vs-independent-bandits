# ---------------------------------------------------------------------------
# Loaded by every page. Engine, theme, and the formatting helpers used inline.
# ---------------------------------------------------------------------------
# R starts in the C locale under some launchers, and then every non-ASCII
# character that passes through R's output layer comes out as an escape:
# a kable caption written with an em-dash renders as <U+2014>. Figures survive
# it because of ragg, printed strings do not. Fixed here rather than in
# .Renviron so that it travels with the repository.
if (!isTRUE(l10n_info()$`UTF-8`)) {
  for (loc in c("en_US.UTF-8", "C.UTF-8", "pl_PL.UTF-8")) {
    if (suppressWarnings(Sys.setlocale("LC_CTYPE", loc)) != "") break
  }
}

suppressMessages({
  library(data.table)
  library(ggplot2)
  library(scales)
})

# Declared only so that renv records them. ragg is the graphics device set in
# _quarto.yml, knitr renders the tables, rmarkdown is what Quarto drives.
if (FALSE) {
  library(ragg)
  library(knitr)
  library(rmarkdown)
}

source("R/market.R")
source("R/policies.R")
source("R/simulate.R")

pal <- list(
  ink = "#1a1a1a", main = "#045a8d", accent = "#b2182b",
  mid = "#8c96a0", light = "#d9e3ea", grid = "#e8e8e6"
)

# One colour per pricing rule, fixed across every chapter, so that a reader who
# has seen one figure can read the next without checking the legend.
rule_colours <- c(
  "one price for everybody" = pal$mid,
  "one bandit per band"        = pal$accent,
  "shared prior across bands"  = pal$main,
  "one demand curve per band"  = pal$ink,
  "prior handed over, not estimated" = "#7b3294"
)

theme_book <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      text = element_text(colour = pal$ink),
      plot.title = element_text(
        face = "bold", size = rel(1.12), hjust = 0,
        margin = margin(b = 3)
      ),
      plot.subtitle = element_text(
        colour = "grey35", size = rel(0.95), hjust = 0,
        margin = margin(b = 10)
      ),
      plot.caption = element_text(
        colour = "grey45", size = rel(0.8), hjust = 0,
        margin = margin(t = 10)
      ),
      plot.title.position = "plot", plot.caption.position = "plot",
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = pal$grid, linewidth = 0.35),
      axis.title = element_text(colour = "grey25", size = rel(0.92)),
      axis.text = element_text(colour = "grey30"),
      strip.text = element_text(face = "bold", hjust = 0, size = rel(0.95)),
      legend.position = "top", legend.justification = "left",
      plot.margin = margin(6, 12, 6, 6)
    )
}
theme_set(theme_book())

# The three rules compared throughout, built for a given market.
standard_rules <- function() {
  list(
    "one price for everybody" = function(m) rule_single_rate(m),
    "one bandit per band"        = function(m) rule_thompson(m, pooled = FALSE),
    "shared prior across bands"  = function(m) rule_thompson(m, pooled = TRUE)
  )
}
learning_rules <- function() standard_rules()[c("one bandit per band", "shared prior across bands")]

# The two learning rules plus the one that uses the shape of demand instead of
# learning each price on its own.
# The two learning rules plus the control that is given the true population
# prior instead of estimating one.
oracle_rules <- function() {
  c(learning_rules(),
    list("prior handed over, not estimated" = function(m) rule_oracle_prior(m)))
}

structure_rules <- function() {
  c(learning_rules(),
    list("one demand curve per band" = function(m) rule_demand_curve(m)))
}

# Rendering budget. Raise both when the argument is settled and you want the
# published version to be smooth; the shape does not change.
CHECKOUTS <- 3000L
REPS <- 30L

# Inline formatting. Every number in the prose comes through one of these.
n0 <- function(x, dg = 3) formatC(x, format = "f", digits = dg)
n1 <- function(x, dg = 3) formatC(x, format = "f", digits = dg, flag = "+")
pc <- function(x, dg = 1) paste0(formatC(100 * x, format = "f", digits = dg), "%")
nk <- function(x) format(x, big.mark = ",", scientific = FALSE)
# Money. `eur` for totals over a campaign, `eur2` for the small per-checkout
# amounts that need cents to be readable.
eur <- function(x, dg = 0) {
  paste0("\u20ac", format(round(x, dg), big.mark = " ", scientific = FALSE,
                          trim = TRUE, nsmall = dg))
}
eur2 <- function(x) eur(x, 2)
rate <- function(x) paste0(formatC(100 * x, format = "f", digits = 1), "%")

# Every chapter ends with this. The full map of the code is given once, in
# chapter 1; everywhere else a single line is enough.
source_note <- function(file, full = FALSE) {
  if (full) {
    cat(sprintf(
      "::: {.callout-note collapse=\"true\"}\n## Where the code lives\nThis chapter runs from `%s`. Shared across all of them: `R/market.R` builds the market, `R/policies.R` holds the three pricing rules, `R/simulate.R` runs campaigns and defines margin given up, and `R/_common.R` carries the plot theme and the formatters.\n:::\n",
      file
    ))
  } else {
    cat(sprintf("\n*Runs from `%s`; shared code in `R/`.*\n", file))
  }
}
