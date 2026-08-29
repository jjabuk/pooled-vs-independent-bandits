# ---------------------------------------------------------------------------
# Pricing rules.
#
# Each one is a closure over its own state with two methods:
#
#   choose(band)                    -> which rate on the card to offer
#   update(band, rate, accepted)    -> record what happened
#
# All of them know the contribution table: the margin over funding and expected
# loss for every (band, rate) pair. That is not learned, it comes from treasury
# and the scorecard. What none of them knows is the take-up rate, and that is
# the only thing any of them estimates.
#
# Thompson sampling is the only learner here on purpose. The question is not
# which algorithm wins, it is what the prior is allowed to know — so everything
# except the prior is held fixed.
# ---------------------------------------------------------------------------

# One posted price for every band. No learning, no exploration.
rule_single_rate <- function(market, rate = single_best_rate(market)) {
  force(rate)
  list(
    label  = "one price for everybody",
    choose = function(band) rate,
    update = function(band, rate, accepted) invisible(NULL),
    tell   = function(new_contribution) invisible(NULL)
  )
}

# Thompson sampling on the take-up rate of every (band, rate) cell.
#
# pooled = FALSE : every cell starts from Beta(1, 1). A band learns nothing
#                  from any other band, ever.
# pooled = TRUE  : the prior for a rate is re-estimated from what the other
#                  bands have already seen at that rate, and refreshed every
#                  `refit_every` checkouts. A band with no history starts
#                  from what the book believes rather than from ignorance.
# `batch` is how often what has been observed is allowed to change what is
# offered. batch = 1 re-decides on every shopper, which is what an automated
# checkout can actually do. Larger values are the lender that revises its grid
# on a schedule: results accumulate, and the posted prices only move when the
# batch closes.
rule_thompson <- function(market, pooled = FALSE, refit_every = 50L,
                          min_trials = 5L, min_bands = 3L,
                          concentration_cap = 200, batch = 1L) {
  G <- market$n_bands
  K <- market$n_rates
  # The margin table is KNOWN, and it is known again the moment it changes. A
  # rise in the cost of money is announced by the funding desk, not discovered
  # from checkouts, so the campaign loop hands the rule the new table through
  # `tell()` rather than leaving it to optimise against a stale one.
  contribution <- market$contribution

  taken <- matrix(0, G, K) # accepted offers, visible to the rule
  passed <- matrix(0, G, K) # declined offers, visible to the rule
  # Observed but not yet acted on, when the rule revises in batches.
  taken_pending <- matrix(0, G, K)
  passed_pending <- matrix(0, G, K)
  alpha <- matrix(1, G, K)
  beta <- matrix(1, G, K)
  seen <- 0L

  # Method of moments on the band-level take-up rates at one rate on the
  # card. Guards, in order: a band needs enough offers for its rate to mean
  # anything, a rate needs enough voting bands, the spread has to be one a Beta
  # can represent, and the concentration is capped so that an early agreement
  # between bands cannot mint a prior no evidence can move.
  refit <- function() {
    for (k in seq_len(K)) {
      n <- taken[, k] + passed[, k]
      ok <- n >= min_trials
      if (sum(ok) < min_bands) next

      p <- taken[ok, k] / n[ok]
      m <- mean(p)
      v <- stats::var(p)
      if (!is.finite(v) || v <= 0 || v >= m * (1 - m)) next

      phi <- m * (1 - m) / v - 1
      alpha[, k] <<- max(0.5, min(m * phi, concentration_cap))
      beta[, k] <<- max(0.5, min((1 - m) * phi, concentration_cap))
    }
  }

  list(
    label = if (pooled) "shared prior across bands" else "one bandit per band",
    choose = function(band) {
      # Sample an take-up rate for every rate on the card, then price it.
      # The winner is the rate with the highest sampled *contribution*, not the
      # one most likely to be accepted — and a rate below this band's
      # break-even can never win, because its contribution is negative.
      theta <- stats::rbeta(
        K,
        alpha[band, ] + taken[band, ],
        beta[band, ] + passed[band, ]
      )
      which.max(theta * contribution[band, ])
    },
    update = function(band, rate, accepted) {
      if (accepted) {
        taken_pending[band, rate] <<- taken_pending[band, rate] + 1
      } else {
        passed_pending[band, rate] <<- passed_pending[band, rate] + 1
      }
      seen <<- seen + 1L
      if (seen %% batch == 0L) {
        taken <<- taken + taken_pending
        passed <<- passed + passed_pending
        taken_pending[] <<- 0
        passed_pending[] <<- 0
      }
      if (pooled && seen %% refit_every == 0L) refit()
      invisible(NULL)
    },
    tell = function(new_contribution) {
      contribution <<- new_contribution
      invisible(NULL)
    },
    state = function() {
      list(taken = taken, passed = passed, alpha = alpha, beta = beta)
    }
  )
}

# ---------------------------------------------------------------------------
# A rule that uses the shape of demand instead of learning each price alone.
#
# Take-up falls as the price rises, in every band, always. The Thompson rules
# above do not know that: they hold one Beta per price and learn each as though
# the others said nothing. This one fits a two-parameter logistic curve per band
# and samples from the uncertainty around its coefficients - Thompson sampling
# over a demand model rather than over a table.
#
# It exists to answer one question honestly: how much is the shared prior worth
# next to simply not throwing the structure away? See `08-what-borrowing-buys`
# for the answer, and for why the comparison flatters this rule.
# ---------------------------------------------------------------------------
rule_demand_curve <- function(market, refit_every = 25L) {
  G <- market$n_bands
  K <- market$n_rates
  r <- market$rates
  contribution <- market$contribution

  taken <- matrix(0, G, K)
  passed <- matrix(0, G, K)
  fits <- rep(list(NULL), G)
  seen <- 0L

  refit_band <- function(b) {
    if (sum(taken[b, ] + passed[b, ] > 0) < 3L) return(NULL)
    fit <- try(suppressWarnings(
      stats::glm(cbind(taken[b, ], passed[b, ]) ~ r, family = stats::binomial())
    ), silent = TRUE)
    if (inherits(fit, "try-error")) return(NULL)
    V <- try(stats::vcov(fit), silent = TRUE)
    if (inherits(V, "try-error") || any(!is.finite(V))) return(NULL)
    L <- try(chol(V), silent = TRUE)
    if (inherits(L, "try-error")) return(NULL)
    list(beta = stats::coef(fit), L = L)
  }

  list(
    label = "one demand curve per band",
    choose = function(band) {
      f <- fits[[band]]
      # Until the band has been quoted at three different prices there is no
      # curve to fit, so it explores at random.
      if (is.null(f) || any(!is.finite(f$beta))) return(sample.int(K, 1))
      b <- f$beta + as.vector(t(f$L) %*% stats::rnorm(2))
      theta <- stats::plogis(b[1] + b[2] * r)
      which.max(theta * contribution[band, ])
    },
    update = function(band, rate, accepted) {
      if (accepted) {
        taken[band, rate] <<- taken[band, rate] + 1
      } else {
        passed[band, rate] <<- passed[band, rate] + 1
      }
      seen <<- seen + 1L
      if (seen %% refit_every == 0L) {
        # `fits[[b]] <- NULL` would delete the element rather than blank it, so
        # the list is assigned into with single brackets.
        for (b in seq_len(G)) fits[b] <<- list(refit_band(b))
      }
      invisible(NULL)
    },
    tell = function(new_contribution) {
      contribution <<- new_contribution
      invisible(NULL)
    },
    state = function() list(taken = taken, passed = passed)
  )
}

# ---------------------------------------------------------------------------
# The control for the shared prior: the population prior handed over rather
# than estimated.
#
# `rule_thompson(pooled = TRUE)` fits the prior for each price from what the
# bands have seen so far, which is itself thin data. This rule is given the
# prior computed from the market's true take-up rates, and never updates it.
# Nothing about it is implementable - it is there to separate two questions
# that otherwise look the same:
#
#   does borrowing between bands help?          <- compare against independent
#   is our estimate of what to borrow any good? <- compare against this
# ---------------------------------------------------------------------------
rule_oracle_prior <- function(market, concentration_cap = 200) {
  G <- market$n_bands
  K <- market$n_rates
  contribution <- market$contribution

  taken <- matrix(0, G, K)
  passed <- matrix(0, G, K)
  alpha <- matrix(1, G, K)
  beta <- matrix(1, G, K)

  # Method of moments on the TRUE take-up rates across bands, at each price.
  for (k in seq_len(K)) {
    p <- market$q_before[, k]
    m <- mean(p)
    v <- stats::var(p)
    if (!is.finite(v) || v <= 0 || v >= m * (1 - m)) next
    phi <- m * (1 - m) / v - 1
    alpha[, k] <- max(0.5, min(m * phi, concentration_cap))
    beta[, k] <- max(0.5, min((1 - m) * phi, concentration_cap))
  }

  list(
    label = "prior handed over, not estimated",
    choose = function(band) {
      theta <- stats::rbeta(K, alpha[band, ] + taken[band, ],
                            beta[band, ] + passed[band, ])
      which.max(theta * contribution[band, ])
    },
    update = function(band, rate, accepted) {
      if (accepted) {
        taken[band, rate] <<- taken[band, rate] + 1
      } else {
        passed[band, rate] <<- passed[band, rate] + 1
      }
      invisible(NULL)
    },
    tell = function(new_contribution) {
      contribution <<- new_contribution
      invisible(NULL)
    },
    state = function() list(taken = taken, passed = passed, alpha = alpha, beta = beta)
  )
}
