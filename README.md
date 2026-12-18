# livecfb: Kalshi CFB spread ladder vs moneyline (v0.11)

Per minute of each game, fit a straight line to the Kalshi spread ladder in probit space:

    probit P(D > x) = μ/σ − x/σ        (D = reference team's final margin)

Slope gives σ̂, intercept gives μ̂. The winner market is **not** used in the fit;
it is carried along as a held-out check (`W_ladder = Φ(μ̂/σ̂)` vs `W_mkt`).

## Run

```r
# from the project root
Rscript tests/test_stage1.R          # parsing, recovery and quality flags on simulated ladders
Rscript tests/test_pipeline_mock.R   # full pipeline against a mocked Kalshi API
Rscript run_stage1_kalshi.R          # real data (public endpoints, no API key)
```

Packages: httr2, jsonlite, dplyr, tidyr, purrr, readr, ggplot2.

## Files

| File | What it does |
|---|---|
| `R/kalshi_pull.R` | List settled `KXNCAAFSPREAD` / `KXNCAAFGAME` markets (live + historical tiers), parse strikes/teams, pull 1-min candles, locate each game, cache per game, build per-game minute grid |
| `R/stage1_probit.R` | Ladder → survival points, per-snapshot WLS probit fit, SEs, quality flags, residuals |
| `R/plots_stage1.R` | σ̂ by game, pooled σ̂, held-out W check, key-number residuals, flags over time, probit plots |
| `R/pipeline.R` | `run_pipeline(cfg)` end to end; `default_cfg()` holds every knob |
| `R/simulate_ladders.R` | Synthetic ladders with known σ(τ) for testing |

## Outputs (`out/`)

**`stage1_snapshots.csv`** (one row per game-minute):
- `flag`, `ok`: quality flag (see below); only `ok` rows feed σ(τ)
- `sigma`, `sigma_se`, `mu`, `mu_se`: fit and standard errors (points)
- `n`: usable strikes; `x_min`, `x_max`, `z_range`: span of strikes used
- `chi2_red`: weighted residual variance relative to quote noise
- `curv`, `curv_t`: quadratic term in the probit plot; nonzero means skew
- `W_mkt`, `W_ladder`: held-out winner mid vs ladder-implied win probability
- `min_to_end`: minutes before the game's last ok snapshot; with a kickoffs CSV also `min_since_kick`, `tau_proxy`

**`game_report.csv`** (one row per game): candles pulled, usable quotes, how the game window was found (`metadata` or `volume-anchor`), and snapshot counts per flag. Games with no fits are also listed in the console.

**`stage1_diagnostics.pdf`:** the plots listed under Files.

## Quality flags

| Flag | Meaning |
|---|---|
| `too_few` | fewer than 3 strikes priced 5–95¢ (pre-listing, post-game, blowouts) |
| `mono` | arbitrage-level inversion in the ladder |
| `flat` | strikes span < 0.5 probit units, so σ is barely identified |
| `implausible` | σ̂ outside 1–30 or \|μ̂\| > 60 |
| `imprecise` | σ̂ SE > 50% of σ̂ |
| `step` | χ² > 10× median: the ladder is a step, not a line (margin collapsed onto a few integers late in decided games) |

## Method notes

- **Weights:** φ(z)² / (h² + 0.01²), where h is the half bid-ask. Only relative weights matter.
- **Residual scale:** shrunk toward the pooled value, because each snapshot has few strikes (`df0 = 4`). `step` snapshots are excluded from the pool.
- **Game window:** settlement (or close) time minus 7 h. If that window yields < 500 usable quotes, the game is relocated using the highest-volume hour of hourly winner-market candles, and minute candles are re-pulled over ±5 h.
- **Cache:** a cached game with too few usable quotes is re-pulled automatically.
- **Prices:** `*_dollars` fields are always dollars. A legacy integer `close` is read as cents.
- **Simulation results:** across 40 games, σ̂ median bias is < 1% at every stage of the game, typical error is 1–2.5%, and 95% intervals cover 88–94%.

## Stage 2: real game clock (v0.4)

```r
Sys.setenv(CFBD_API_KEY = "<your key>")   # or CFBD_API_KEY=<key> in ~/.Renviron
source("run_stage2.R")                      # needs stage 1's out/ and cache/
Rscript tests/test_stage2_mock.R            # mocked end-to-end test
```

| File | What it does |
|---|---|
| `R/cfbd_pull.R` | CFBD client (games, teams, plays, lines); every request cached in `cache/cfbd/` |
| `R/game_clock.R` | Match Kalshi games to CFBD; plays → clock; align wallclock to the market; assign τ |
| `R/stage2.R` | σ(τ) fit, single-line transfer error, key-number excess (history and Kalshi) |
| `R/plots_stage2.R`, `R/pipeline2.R` | Diagnostics and `run_stage2(cfg)` |

**How the clock is joined**
- Each Kalshi game is matched to a CFBD game by date and team names or abbreviations. The match is then checked against the Kalshi winner-market result.
- A whole-hour timezone shift is suggested by comparing the first play with CFBD's scheduled kickoff. It is kept only if it improves the market-vs-scoreboard fit, because a weather delay also puts the first play hours after the schedule. That case broke two real games in v0.4.
- The remaining offset is searched within ±10 minutes. It is chosen so that μ̂ best tracks the current margin plus the pregame spread × τ over the whole game. On real games CFBD wallclock was accurate to a couple of minutes.
- The offset comes out about 2 minutes early, because the market prices in a score during the drive. That is under 1% of τ.
- v0.3 matched single scores to μ̂ jumps instead. That method rejected 11 of 40 real games and gave 5 others offsets of 57–116 minutes, because by the time a score posts μ̂ has already moved.
- A game is excluded, and the reason written to `stage2_clock_report.csv`, when:
  - it has no CFBD match,
  - the CFBD result disagrees with Kalshi's,
  - its plays have no wallclock, or
  - μ̂ and the scoreboard disagree badly (RMSE > 8 points).

**Outputs (`out/`)**
- `stage2_snapshots.csv`: the stage-1 rows plus `tau`, `phase` (pregame/Q1–Q4/half/OT/post), `ref_margin_now`, `near_score` and `clock_ok`
- `stage2_sigma_fit.csv`: σ(τ) = √((a + b·S)² τ^β + c²) with game-bootstrap 95% CIs. S is the absolute pregame spread.
- `stage2_transfer_error.csv`: error of a normal moneyline built from one near-the-money line, against the winner market, by line and stage
- `stage2_keynumbers.csv`: excess probability of a final margin of exactly k over a normal, CFBD history vs Kalshi pregame ladders
- `stage2_diagnostics.pdf`

## Stage 3: empirical transfer function (v0.5)

```r
source("run_stage3.R")                       # CFBD key needed; ~20 new drive calls
Rscript tests/test_stage3_mock.R             # synthetic history + brute-force truth

tab <- readRDS("out/transfer_model.rds")
fair_moneyline(tab, spread = -3.5)                                   # pregame, -110/-110
fair_moneyline(tab, spread = -3.5, price = -120, price_opp = +100,
               tau = 0.4, margin_now = 3, pregame_spread = -6)       # live
```

**No normal distribution.** For every historical drive start, the model records:
- the share of regulation left (τ),
- the score,
- the regulation margin still to come (R).

Data are 10 seasons of CFBD drives with closing lines.

**The model**
- **Distribution:** P(R | τ, expected margin to come) is estimated directly from those games. It is smoothed over nearby games, and the team and opponent views are pooled.
- **Final margin:** current margin + R. Key numbers arise naturally where the current margin plus 3s and 7s land.
- **Ties:** a regulation tie goes to overtime, using the empirical OT margin distribution. OT win probability tilts with the pregame spread.
- **Transfer:** given the line, the devigged price, τ and the current margin, find the expected margin to come that reproduces the cover probability. Then read off P(win).
- **Thin data:** cells with few comparable games borrow the nearest well-populated cell's shape, exponentially tilted to the right mean. Every price reports `support` and `thin`.

| File | What it does |
|---|---|
| `R/history.R` | Drives + lines → per-game and per-drive-state history, with consistency checks |
| `R/empirical_transfer.R` | Model table, `transfer()`, `fair_moneyline()`, `transfer_lookup()` |
| `R/stage3.R` | Leave-one-season-out pregame validation (empirical vs normal vs closing book moneylines); Kalshi comparison (normal vs empirical) |
| `R/plots_stage3.R`, `R/pipeline3.R` | Diagnostics and `run_stage3(cfg)` |

**Outputs (`out/`)**
- `transfer_model.rds`: the model
- `stage3_transfer_lookup.csv`: fair moneylines at −110 by line and τ
- `stage3_history_validation.csv`, `stage3_history_by_line.csv`
- `stage3_transfer_error.csv`
- `stage3_history_dispersion.csv`: spread of final margins around the closing line, by season (era check)
- `stage3_dispersion_vs_kalshi.csv`: spread of the margin still to come, history vs the Kalshi ladder, by τ
- `stage3_diagnostics.pdf`

The lookup leaves cells blank when a −110 line is impossible at that point of a tied game, for example −14 with 6 minutes left.

**Synthetic test:** a drive-level simulator with 7/6/8-point TDs, 3-point FGs and overtime. Against brute-force truth, the model is within 0.03–1.9 points of win probability, where a normal is off by 2.5–4.6 points.

**Caveat:** in-game, the model needs the current score as well as τ, because the lumps of the final margin sit at the current margin plus scoring combinations.

## Market efficiency: spread ladder vs moneyline (v0.7)

```r
source("run_efficiency.R")          # needs out/stage2_snapshots.csv; no API calls
Rscript tests/test_efficiency.R     # simulated leader/follower, both ways round
```

`R/efficiency.R` runs three tests:
- **Price discovery (error correction):** when the winner market and the spread-implied price disagree, which one moves to close the gap? A noise-robust version measures the gap 2 minutes before the window.
- **Lead–lag:** does one market's 1-minute change predict the other's next minute? Split by pregame, around scores, and the rest.
- **Accuracy vs outcome:** log loss and Brier at fixed points of the game.

**Result on 40 games:** the winner market leads. The spread-implied price closes 29% of a gap within a minute and 57% within 10 minutes; the moneyline barely moves. In-game, the spread follows the moneyline by about a minute in 35 of 40 games. Accuracy can't be separated with 40 games.

Outputs: `out/efficiency_price_discovery.csv`, `out/efficiency_lead_lag.csv`, `out/efficiency_accuracy.csv`.

## Full-sample efficiency test (v0.8, updated in v0.9)

```r
source("run_universe.R")              # every Kalshi CFB game with a ladder; resumable
Rscript tests/test_universe_mock.R    # 40 simulated games through mocked Kalshi + CFBD
```

**Scale**
- **Pull:** the first real run covered 1,588 games and took about 2.5 hours. It processes one game at a time and caches each game's fits, so a rerun only pulls games new to the listing.
- **Clock:** about 25–40 CFBD calls, because play-by-play is pulled by week. FCS-vs-FCS games aren't in CFBD's FBS response, so weeks that have them get a second, FCS call.
- **Thin ladders:** when the ladder is too thin to align the clock to the market, the CFBD wallclock is used as is, minus 1 minute. On the 595 games aligned to the market in the first real run, no timezone fix was needed and the fitted offset changed the fit by about 0.1 point. The fallback still requires 30+ in-game minutes with prices that move with the score. `clock_src` says which clock each game got.
- **Outcomes:** come from the settled Kalshi winner markets. A winner event keyed with the teams the other way round is matched to its spread event by date and team codes.
- **Coverage:** `universe_coverage.csv` (also printed) counts the Kalshi events listed per week, so gaps in the listing show up.

**Spread-implied win probability, two versions**
- `W_local` (primary): the strikes either side of zero, interpolated at 0 in probit space. Final margins can't be 0 and are rarely ±1, so this is nearly model-free. On simulated ladders it was within 0.4 points of the truth (median).
- `W_ladder`: the full-ladder normal fit Φ(μ̂/σ̂). It carries up to about 1 point of model error.

**Analyses** (`R/efficiency.R`)
- Price discovery and lead–lag (as in v0.7). Price discovery is also run on windows without a score. A score moves both prices far more than any gap does, so a few windows where a big score happens to follow a gap can otherwise decide the slopes. In simulation, one late-game game moved the all-window spread share from 0.11 to 0.54; the score-free version stayed at 0.11.
- Accuracy by checkpoint, plus pooled per game with `mde_80`: the smallest difference the sample can detect 80% of the time.
- Encompassing logit: does either market add information the other lacks?
- Calibration slope of each market.
- Leader vs relative liquidity (ladder volume / winner volume).
- The headline numbers by subsample: clock source, season, division, and ladder volume (absolute, and relative to the winner market).
- `W_local` no longer needs a usable full-ladder fit, only the strikes either side of zero. Games whose clock was rejected are excluded.

**Outputs (`out_universe/`)**
- `universe_games.csv`, `universe_clock_report.csv` (now with `clock_src`, `season`, `division`), `universe_coverage.csv`
- `universe_snapshots.rds`
- `efficiency_*_{local,fit}.csv`, including `efficiency_by_sample_*` and `efficiency_lead_lag_per_game_*`
- `efficiency_diagnostics.pdf`

**v0.9 fixes**
- **Efficiency crash:** a thin game with no consecutive in-game price changes crashed the lead–lag step. Correlations now return NA for such games. Each analysis is also wrapped so that one failure doesn't stop the rest.
- **`clock_ok`:** in the snapshots it was taken from the stage-1 fit's `ok` column (a dplyr data-masking slip), not from the clock join. So rows from games whose clock was rejected could pass `filter(ok, clock_ok)`. In the 40-game runs that was at most one game.

## Market making on the ladder (v0.10)

```r
source("run_market_making.R")          # needs out_universe/ + cache/ from run_universe.R
Rscript tests/test_market_making.R     # unit checks + simulated lagging / non-lagging ladders
```

The winner market leads the ladder (v0.9). `R/market_making.R` prices every strike off the moneyline and backtests trading the ladder at those prices.

**Fair value of each strike**
- `ladder`: the strike's own mid. This is the benchmark: quoting with no outside information.
- `shift`: the ladder's own shape, moved so that its win probability matches the moneyline: probit(p_x) + probit(W_ml) − probit(W_local). It is exact for a normal ladder that is right in shape but stale in level.
- `history`: the stage-3 empirical model. It finds the expected margin to come that gives P(win) = W_ml for the time left and score, then reads off P(final margin > x). It needs `out/transfer_model.rds`.

**Tests** (one contract per trade, held to settlement; at most 5 contracts per strike each way)
- **Fair value:** log loss against each strike's result. A second measure is how much of (fair − mid) shows up in the result and in the mid 1, 5 and 15 minutes later.
- **Taker:** buy at the ask (or sell at the bid) when the fair value clears it by the taker fee plus a threshold. It is run at the same minute's quotes (an upper bound) and at the next minute's quotes (one minute of latency).
- **Maker:** quote fair ± delta every minute without crossing the market. Fill rules:
  - `close`: the next minute's closing quote crosses our price. This is pessimistic.
  - `touch`: the minute's lowest ask or lowest trade reaches our bid (or the highest bid/trade reaches our ask), and our quote had improved the market, so it was first in line.
  - `through`: the market goes through our price.
- **Ranges:** `touch` and `through` need each minute's range, which step `ohlc` re-pulls for strikes ever priced 3–97¢. It takes about an hour and is resumable.
- **Fees** (Kalshi schedule): taker 0.07·P(1−P); maker 0.0175·P(1−P). The maker fee assumes the spread series charges one; set `cfg$maker_fee <- 0` if it doesn't.
- **Two P&L measures:** P&L to settlement is the truth, but it is noisy, because every strike in a game settles off one score. `markout15` (the mid 15 minutes later minus the trade price) measures the same edge more precisely.

**Simulation** (48 games with a ladder that closes 40% of its gap to the moneyline each minute, against 48 that don't lag)
- **Catching up:** the lagging ladder moves toward the shift fair value (5-minute slope 0.54, against 0.09 for the null).
- **Taker, same-minute quotes:** marks out at +5.1¢ (null −1.0¢).
- **Taker, one minute of latency:** loses, because the simulated ladder catches up within about a minute.
- **Maker:** quoting around the shift fair value beats quoting around the mid by 0.3¢ per fill (null: 0).
- **No look-ahead:** changing all data after a given minute leaves every fair value up to it unchanged.

**Limits:** no queue position, displayed size or order-book depth (minute candles only). Each fill is one contract. A quote that improved the market is assumed to be first in line.

**Outputs (`out_universe/`):** `mm_fair_value.csv`, `mm_information.csv`, `mm_disagreement.csv`, `mm_pnl.csv`, `mm_pnl_by_segment.csv`, `mm_pnl_by_liquidity.csv`

## Which market moves first (v0.11)

```r
source("run_update.R")       # pull games not yet cached, redo clock + efficiency, then the timing tests
source("run_leadership.R")   # timing tests only, on what is already in out_universe/ (no API calls)
Rscript tests/test_leadership.R
```

`R/leadership.R` asks one question: in-game, does the Kalshi moneyline or the Kalshi spread ladder move first? Four tests, all on timing:
- **Lagged correlation:** the moneyline's 1-minute change against the spread's change 1–5 minutes later, and the reverse. Correlations are used because quote noise in either market weakens both directions equally.
- **Solo moves:** one market moves 3¢+ in a minute while the other hasn't moved. Does the other follow, and does the mover keep its move?
- **Scores:** the share of each market's repricing (5 minutes before to 5 after) done by each minute. Both markets share one clock, so clock error cancels.
- **Game by game:** does one market's last 3 changes predict the other's next change? No own lags, because conditioning on them gave 18–23% false positives in simulation when one market is noisier.

Simulated games confirm each test names the leader both ways round, and names nobody when neither market lags, including when the spread is just noisier.

**Result on the 18 Dec 2026 data** (1,263 games in the efficiency tests, 1,159 with in-game data for the timing tests; files in `results/2026-12-18/`, chart in `leadership_small.png`)

| Test | Moneyline first | Spread first |
|---|---|---|
| Lagged correlation, 1 min | 0.071 ± 0.007 | 0.039 ± 0.006 |
| Lagged correlation, summed 1–5 min | 0.095 | 0.033 |
| Share of a score's repricing done in the score minute (1,335 scores) | 68% | 64% (same-score gap 6 points ± 1.3) |
| Games where its past moves predict the other's (486 games) | 28% | 18% |
| Solo 3¢+ moves: share the mover keeps after 5 min | 100% | 77% |
| Solo 3¢+ moves: share the other market makes within 5 min | 9% ± 4% | −12% ± 5% |

Every test leans to the moneyline and none to the spread, but the lead is small. Most co-movement is inside the same minute (correlation 0.80), which minute candles can't split. Before kickoff neither leads. The moneyline is also slightly more accurate in-game (log loss lower by 0.005 ± 0.002, z = −2.8).

The lead disappears in two places: the fourth quarter (0.03 against −0.01), and the third of games where the ladder trades closest to the winner market's volume (the spread follows in 48% of those games).

The 6 Nov 2026 run (776 games with in-game data) gave the same picture: 0.082 against 0.039, 69% against 64%, 29% against 14%. Its files are in `results/2026-11-06/`.

**Limits**
- Kalshi only. This says nothing about sportsbook spreads (CRIS, Pinnacle) against Kalshi's moneyline.
- Minute resolution. Trade-level data would be needed to see inside the minute.
- About 190 games from four early-2025 weeks have ladders listed only on the favourite's side (6–7 strikes, none near zero), so they have no spread-implied win probability.

**v0.11 fixes**
- **Winner events dated a day early:** from mid-October 2026 Kalshi keyed many winner events a day before their spread events. They are now matched by team codes with dates within a day, which recovers 70 games.
- **Stale play-by-play:** a CFBD week cached before its last game was played is fetched again.

**Market-making backtest, run 7 Nov 2026** (`run_market_making.R`): no configuration made money after fees. Taking at same-minute quotes earned 0.2–0.9¢ per contract before a 1.2–1.4¢ fee. Quoting around the moneyline-based fair value lost less than quoting around the strike's own mid (about −1.0¢ against −1.7¢ per fill), so the moneyline does carry information the ladder lacks, but not enough to cover fees and adverse selection.

## Known gaps

- Stage 1's `tau_proxy` (a 200-minute game) is superseded by stage 2's `tau`.
- The normal can't represent key numbers. `plot_key_numbers()` measures how far real ladders depart from it.
- Late game, few strikes sit inside 5–95¢ and ladders become steps. That regime needs a discrete scoring model.
