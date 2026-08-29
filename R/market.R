# ---------------------------------------------------------------------------
# The market: instalment plans offered at a merchant's checkout.
#
# A shopper reaches the checkout with a basket and is offered the option to pay
# in instalments. The provider chooses which APR to put in front of them from a
# short RATE CARD - a handful of prices it is willing to quote. The shopper
# takes the plan or pays another way.
#
# The card is applied per BAND. A band is one row of the pricing grid: the
# risk band from the scorecard, in practice crossed with the merchant category
# and the basket size, which is what turns six bands into sixty.
#
# Three things differ across bands, and all three are mechanical:
#
#   expected loss     higher for weaker bands, so a weak band needs a higher
#                     price simply to break even
#   price sensitivity higher for stronger bands - a shopper with a card in
#                     their pocket has an alternative and uses it
#   adverse selection raising the price does not only cost volume, it changes
#                     who is left, and the ones left are worse
#
# The provider KNOWS the expected loss and the cost of funds. What it does not
# know is who will take the plan. That asymmetry is the whole problem: the risk
# model is given, the demand model has to be learned one checkout at a time.
# ---------------------------------------------------------------------------

# An ordinary basket for a plan paid over twelve months: electronics, furniture,
# a bicycle. Everything measured in money is measured per checkout, in euro.
BASKET <- 600
FUNDING_COST <- 0.08 # cost of funds plus servicing, as a share of the basket

make_market <- function(n_bands = 12L,
                        rates = seq(0.10, 0.30, by = 0.01),
                        loss_lo = 0.015, loss_hi = 0.105,
                        selection = 0.70,
                        sens_hi = 20, sens_lo = 8,
                        takeup_at_own_breakeven = 0.72,
                        basket = BASKET,
                        funding_cost = FUNDING_COST,
                        shock_at = NULL,
                        shock_type = c("demand", "funding"),
                        shock_size = NULL) {
  shock_type <- match.arg(shock_type)
  if (is.null(shock_size)) shock_size <- if (shock_type == "demand") 1.0 else 0.02

  b <- seq_len(n_bands)
  u <- if (n_bands == 1L) 0 else (b - 1) / (n_bands - 1)
  loss <- loss_lo + u * (loss_hi - loss_lo)
  sens <- sens_hi + u * (sens_lo - sens_hi)

  breakeven <- funding_cost + loss
  intercept <- stats::qlogis(takeup_at_own_breakeven) + sens * breakeven

  takeup <- function(shift = 0) {
    outer(b, seq_along(rates), function(i, k) {
      stats::plogis(intercept[i] - shift - sens[i] * rates[k])
    })
  }

  # ADVERSE SELECTION. The shoppers who walk away first are the ones with a
  # card and a better alternative; the ones who stay are the ones without. So
  # the pool that takes the plan gets worse as the price rises, and it gets
  # worse faster the higher you go, because the good ones have already gone:
  #
  #   loss_b(r) = loss_b * (1 + selection * ((r - r_lo) / (r_hi - r_lo))^2)
  #
  # `selection` is how much worse the pool is at the top of the card than at
  # the bottom. The square is the assumption: the pool degrades slowly while
  # everyone else's price is still worse than yours, then quickly once it is
  # not.
  #
  # This is the mechanism that separates lending from ordinary retail pricing.
  # Without it, price costs volume and nothing else, and the model is a retail
  # pricing model wearing a lending vocabulary.
  span <- max(rates) - min(rates)
  loss_at <- function(i, k) {
    loss[i] * (1 + selection * ((rates[k] - min(rates)) / span)^2)
  }

  # What the provider earns on a plan that is taken: the margin over funding
  # and the expected loss of the pool that took it, on the basket.
  contribution <- outer(b, seq_along(rates), function(i, k) {
    basket * (rates[k] - funding_cost - loss_at(i, k))
  })

  # The same book priced by someone who believes a higher price costs volume
  # but not quality. Kept only so a chapter can show what that belief costs.
  contribution_naive <- outer(b, seq_along(rates), function(i, k) {
    basket * (rates[k] - funding_cost - loss[i])
  })

  # Two different things can move mid-campaign, and the difference between them
  # is the point of `08-when-the-market-moves.qmd`.
  #
  #   demand  - a competitor undercuts, or the merchant adds a rival provider
  #             at the same checkout. Take-up falls at every price. This
  #             invalidates what the rule LEARNED.
  #   funding - the central bank moves. Break-even rises for every band, so
  #             the profitable prices move. This changes only what it was TOLD.
  q0 <- takeup(0)
  q1 <- if (is.null(shock_at)) NULL else if (shock_type == "demand") takeup(shock_size) else q0
  c1 <- if (is.null(shock_at)) NULL else if (shock_type == "funding") {
    outer(b, seq_along(rates), function(i, k) {
      basket * (rates[k] - funding_cost - shock_size - loss_at(i, k))
    })
  } else contribution

  m <- list(
    rates = rates, n_bands = n_bands, n_rates = length(rates),
    basket = basket, funding_cost = funding_cost,
    loss = loss, sensitivity = sens, breakeven = breakeven,
    selection = selection,
    loss_realised = outer(b, seq_along(rates), loss_at),
    contribution = contribution,
    contribution_naive = contribution_naive,
    shock_at = shock_at,
    shock_type = if (is.null(shock_at)) NA_character_ else shock_type,
    shock_size = shock_size,
    q_before = q0, q_after = q1,
    # The margin table after the shock. For a demand shock it is unchanged; for
    # a funding shock it is what the provider is told the moment rates move.
    contribution_after = if (is.null(shock_at)) contribution else c1,
    value_before = q0 * contribution,
    value_naive = q0 * contribution_naive,
    value_after = if (is.null(shock_at)) NULL else q1 * c1
  )

  m$best_rate_before <- max.col(m$value_before, ties.method = "first")
  m$best_value_before <- apply(m$value_before, 1, max)
  if (!is.null(shock_at)) {
    m$best_rate_after <- max.col(m$value_after, ties.method = "first")
    m$best_value_after <- apply(m$value_after, 1, max)
  }
  m
}

# What the market looks like at a given point in the campaign.
market_at <- function(market, t) {
  if (is.null(market$shock_at) || t <= market$shock_at) {
    list(q = market$q_before, value = market$value_before,
         best_value = market$best_value_before, best_rate = market$best_rate_before)
  } else {
    list(q = market$q_after, value = market$value_after,
         best_value = market$best_value_after, best_rate = market$best_rate_after)
  }
}

# The price a provider would post if it refused to price by band at all: one
# rate for every checkout, the one with the best average contribution. This is
# where a provider starts before it has a pricing function.
single_best_rate <- function(market) which.max(colMeans(market$value_before))
