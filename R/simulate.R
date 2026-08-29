# ---------------------------------------------------------------------------
# The campaign, and the only measure used in this book.
#
# One checkout arrives, the rule offers it a rate from the card, the
# shopper takes it or does not. What we charge the rule is the FOREGONE
# CONTRIBUTION MARGIN: the difference, in złoty, between the best expected
# contribution available in that band and the expected contribution of the rate
# it actually offered.
#
# Expected, not realised: a realised measure would add the coin flip of one
# shopper's decision on top of the quantity being measured. Cumulative over
# the campaign, this is money the lender could have earned and did not.
# ---------------------------------------------------------------------------

run_once <- function(market, make_rule, checkouts = 3000L, seed = 1L) {
  set.seed(seed)
  rule <- make_rule(market)

  bands <- sample.int(market$n_bands, checkouts, replace = TRUE)
  # Common random numbers: both rules see the same shoppers in the same order
  # and the same luck. `luck` is drawn before the campaign starts so a rule's
  # own sampling cannot shift the stream.
  luck <- stats::runif(checkouts)
  step <- numeric(checkouts)
  # Share of the margin that was available in that band and was actually
  # earned. Unlike złoty, this is comparable across a shock that moves the
  # optimum itself — after competitors reprice there is simply less to win, and
  # a rule should not be credited for that.
  got <- numeric(checkouts)

  # The market state only changes if the market has a shock in it, so resolve
  # it once per regime rather than once per checkout.
  now <- market_at(market, 0L)
  switch_at <- if (is.null(market$shock_at)) Inf else market$shock_at

  for (i in seq_len(checkouts)) {
    if (i == switch_at + 1L) {
      now <- market_at(market, i)
      # Whatever the provider is told rather than has to learn, it is told now.
      rule$tell(market$contribution_after)
    }
    g <- bands[i]
    k <- rule$choose(g)
    accepted <- luck[i] < now$q[g, k]
    rule$update(g, k, accepted)
    step[i] <- now$best_value[g] - now$value[g, k]
    got[i] <- now$value[g, k] / now$best_value[g]
  }
  list(foregone = cumsum(step), captured = got)
}

# One campaign is one chain of coin flips. Nothing in this book is plotted from
# a single one.
run_many <- function(market, rules, checkouts = 3000L, reps = 30L,
                     seed_base = 1000L) {
  out <- vector("list", length(rules) * reps)
  i <- 0L
  for (nm in names(rules)) {
    for (r in seq_len(reps)) {
      i <- i + 1L
      one <- run_once(market, rules[[nm]], checkouts, seed = seed_base * r + 7L)
      out[[i]] <- data.table::data.table(
        rule = nm, rep = r, t = seq_len(checkouts),
        foregone = one$foregone, captured = one$captured
      )
    }
  }
  data.table::rbindlist(out)
}

# Mean foregone margin with a band, thinned so that ggplot is not asked to draw
# a quarter of a million invisible points.
summarise_runs <- function(runs, every = 10L, lo = 0.1, hi = 0.9) {
  s <- runs[t %% every == 0L, .(
    mean = mean(foregone),
    lo   = stats::quantile(foregone, lo),
    hi   = stats::quantile(foregone, hi)
  ), by = .(rule, t)]
  s[, rule := factor(rule, levels = unique(runs$rule))]
  s[]
}

# Foregone margin at the end of the campaign. Every comparison in the book comes
# down to this number and the spread around it.
final_cost <- function(runs) {
  runs[t == max(t), .(
    mean = mean(foregone),
    sd   = stats::sd(foregone),
    lo   = stats::quantile(foregone, 0.1),
    hi   = stats::quantile(foregone, 0.9)
  ), by = rule]
}

# The difference between two rules, with the standard error of that difference.
# Reported everywhere as "measured" or "not measured" against two of them.
compare <- function(runs, baseline, challenger) {
  f <- final_cost(runs)
  setkey(f, rule)
  b <- f[baseline]
  c_ <- f[challenger]
  n <- runs[t == max(t) & rule == baseline, .N]
  se <- sqrt((b$sd^2 + c_$sd^2) / n)
  list(
    baseline = b$mean, challenger = c_$mean,
    saved = b$mean - c_$mean,
    saved_share = (b$mean - c_$mean) / b$mean,
    se = se, se_share = se / b$mean,
    measured = abs(b$mean - c_$mean) > 2 * se
  )
}

# A single instrumented campaign, kept so that a chapter can look at what a rule
# believed at a few moments rather than only at what it cost.
run_trace <- function(market, make_rule, checkouts, checkpoints, seed = 1L) {
  set.seed(seed)
  rule <- make_rule(market)
  bands <- sample.int(market$n_bands, checkouts, replace = TRUE)
  snaps <- list()
  now <- market_at(market, 0L)
  switch_at <- if (is.null(market$shock_at)) Inf else market$shock_at
  for (i in seq_len(checkouts)) {
    if (i == switch_at + 1L) now <- market_at(market, i)
    g <- bands[i]
    k <- rule$choose(g)
    accepted <- stats::runif(1) < now$q[g, k]
    rule$update(g, k, accepted)
    if (i %in% checkpoints) snaps[[as.character(i)]] <- rule$state()
  }
  snaps
}

# The paired difference between two rules. Both rules see the same sequence of
# checkouts under the same seed, so the comparison can be made replication by
# replication instead of between two noisy averages — which is what makes the
# sweep in chapter 6 readable at all.
paired_saving <- function(runs, baseline, challenger) {
  w <- data.table::dcast(runs[t == max(t)], rep ~ rule, value.var = "foregone")
  b <- w[[baseline]]
  c_ <- w[[challenger]]
  d <- b - c_
  se <- stats::sd(d) / sqrt(length(d))
  list(
    baseline = mean(b), saved = mean(d), se = se,
    share = mean(d) / mean(b), se_share = se / mean(b),
    measured = abs(mean(d)) > 2 * se
  )
}

# Share of available margin captured, averaged in blocks. This is the measure
# used wherever the market moves mid-campaign.
capture_profile <- function(runs, block = 250L) {
  runs[, .(captured = mean(captured)),
       by = .(rule, t = ((t - 1L) %/% block) * block + block %/% 2L)]
}

# One campaign with every choice recorded, for the chapters that want to show
# what the rule did rather than what it believed.
run_log <- function(market, make_rule, checkouts, seed = 1L) {
  set.seed(seed)
  rule <- make_rule(market)
  bands <- sample.int(market$n_bands, checkouts, replace = TRUE)
  k <- integer(checkouts)
  took <- logical(checkouts)
  now <- market_at(market, 0L)
  for (i in seq_len(checkouts)) {
    b <- bands[i]
    k[i] <- rule$choose(b)
    took[i] <- stats::runif(1) < now$q[b, k[i]]
    rule$update(b, k[i], took[i])
  }
  data.table::data.table(t = seq_len(checkouts), band = bands, k = k, took = took)
}
