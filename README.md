# How much is it worth to price a band with what the other bands know?

A shopper reaches an online checkout and is offered an instalment plan. The provider picks a
price from its own card, according to the risk band. It knows what each band costs to lend to,
because that comes from the scorecard, and what money costs, because that comes from treasury.
What it does not know is **who will take the plan** — and raising the price does not only cost
volume, it changes who is left, because the shoppers with a card in their pocket leave first.

The product matters: an automated checkout can price every shopper, a credit card posted at one
rate for everyone cannot, and the whole question would disappear.

Every cell of the grid can learn that alone. Or a cell with no history can start from what the
other cells already established. Seven short chapters on how much the second is worth, where it
stops being worth anything, and what happens when the market moves underneath it.

R, Quarto, reproducible, no data to download.

**→ [Read the analysis](https://jjabuk.github.io/pooled-vs-independent-bandits/)**

## Two findings

**Borrowing helps only over a range of grid sizes, and outside it, it hurts.** Sweeping the same
traffic across books cut into 2 to 288 bands gives a hump that crosses zero: nothing on a book of
two or three bands, 3.5% to 7.7% of the margin given up saved between 4 and 48 bands, and a
measured **loss** of up to 3.5% past 96 bands. A shared prior is not free information — it is
estimated from the same thin traffic as everything else, and when nobody has enough history it
spreads the error instead of the evidence.

**Only some kinds of change hurt.** When the cost of funds rises, the optimal rate moves in most
bands and neither rule loses a basket of margin — because nothing that was *learned* became wrong, only
what was *told*. When competitors reprice, what was learned becomes wrong, capture falls from
87% to 84% of available margin and neither rule recovers before the campaign ends. Neither
forgets, and borrowing does not help, because the shared prior is fitted on the same stale
counts as everything else.

The second finding names the missing mechanism: discounting, a sliding window, or break
detection. That is the next question, and it is not in this pilot.

## The setup

$$q_g(r) = \operatorname{logit}^{-1}(a_g - b_g r), \qquad
\text{contribution}_g(r) = \text{principal} \times (r - \text{funding} - \text{loss}_g)$$

Expected loss rises across bands, so a weak band needs a higher rate simply to break even.
Rate sensitivity falls across bands, because the shoppers with the best files are the ones
with somewhere else to go. Between them, the rate that earns most lands in a different place for
every band — for a reason, not by assumption.

Three pricing rules, all Thompson sampling on the take-up rate of each (band, rate) cell, so
that the only thing that varies is what the prior is allowed to know:

One bandit is the pricing rule for one band — institutionally, an analyst who owns that band
and sees nobody else's results. There is one unknown per (band, rate) pair, 108 of them, and
one Beta distribution holding the belief about each.

| Rule | Prior |
|---|---|
| `rule_single_rate` | none — one posted price for every band, no learning |
| `rule_thompson(pooled = FALSE)` | `Beta(1, 1)` everywhere; bands never learn from each other |
| `rule_thompson(pooled = TRUE)` | per price, a `Beta` fitted by method of moments to the take-up of the bands that have history, refreshed every 50 checkouts |

`rule_thompson(batch = n)` holds the decision still for `n` checkouts at a time, which is how a
provider revising a grid on a schedule would work. Chapter 8 measures what that costs.

**What is measured** is the margin given up: for every checkout, the contribution of the best
rate for its band minus the contribution of the rate actually offered, in basket of margin. Expected, not
realised — a realised measure would add one shopper's coin flip on top of the quantity being
measured. Where a shock moves the optimum itself, the measure switches to the *share of
available margin captured*, which stays comparable across the break.

**Nothing is plotted from a single campaign.** Individual runs cross often enough that either
rule can be made to look like the winner by choosing a seed. Both rules see the same sequence of
checkouts under the same seed, so every comparison is a paired difference with a standard
error on it, and anything inside two of them is reported as not measured.

## Requirements

- R ≥ 4.4
- [Quarto](https://quarto.org/docs/get-started/) ≥ 1.7 — needed to re-render the site

## Install

Package versions are pinned with [renv](https://rstudio.github.io/renv/):

```r
renv::restore()
```

## Build and run

```bash
quarto render             # -> docs/
```

There is no data step. The market is built by `R/market.R` from fixed parameters, so every
figure is reproducible from the repository alone. A full render takes a few minutes, most of it
in `08-how-finely-to-cut-the-card.qmd`, which runs fifteen grid sizes.

The rendering budget is `CHECKOUTS` and `REPS` in `R/_common.R`, plus `SWEEP_REPS` in chapter
6. Raising them narrows the bands; it does not change the shape.

## Layout

```
R/market.R      bands, rate card, contribution, adverse selection, the two shocks
R/policies.R    the three pricing rules and the empirical-Bayes shared prior
R/simulate.R    the campaign loop, replications, paired comparison, capture profile
R/_common.R     plot theme, palette, inline formatters, rendering budget

index.qmd                              the question and the three answers
01-the-words.qmd                       the setting, the words, how long a campaign is
02-the-checkout.qmd                    what is priced and who sets the price
03-the-rate-card.qmd                   twenty-one prices, twelve bands, how they differ
04-what-a-plan-earns.qmd               margin, and how it changes with the price
05-how-the-rule-works.qmd              one checkout from start to finish
06-one-bandit-per-band.qmd             what learning costs when bands do not share
06-the-shared-prior.qmd                how a band uses what other bands learned
07-what-borrowing-buys.qmd             the two rules over a full campaign
08-how-finely-to-cut-the-card.qmd      the hump, from 2 to 288 bands
09-when-the-market-moves.qmd           two kinds of change, and batching
10-what-came-out-of-it.qmd             the four findings, and what they are worth

limitations.qmd                        appendix: what is assumed and what it costs
method-note.qmd                        appendix: why every result uses many campaigns
references-list.qmd                    appendix: sources
```


## Publishing

```bash
quarto render
git add docs && git commit -m "rebuild site"
git push
```

GitHub Pages serves `docs/` off the branch: **Settings → Pages → Deploy from a branch → main →
/docs**.

## Licence

MIT.
