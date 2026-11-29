# CSI 300 Multi-Factor Stock Selection

An R backtest for long-only equity strategies. It ranks historical CSI 300 constituents at each trading day's close, simulates orders at the next session's opening auction, and compares portfolio performance with the CSI 300 Total Return Index (H00300).

## Quick start

Use R 4.3.3 (the version in `renv.lock`), `curl`, `tar`, and a SHA-256 tool (`sha256sum`, `shasum`, or Windows `certutil`). From the project root, run:

```sh
Rscript --vanilla scripts/install_dependencies.R
Rscript --vanilla scripts/pull_data.R
Rscript --vanilla run.R
```

The installer restores the locked packages into `.library/`. The data script downloads and verifies a pinned Qlib archive (about 573 MB) containing daily prices, the exchange calendar, and historical CSI 300 membership. It fetches any missing benchmark levels, including the risk signal's warm-up, from China Securities Index. For a predownloaded copy of the same archive, pass its path to `scripts/pull_data.R`. [Qlib data release](https://github.com/chenditc/investment_data/releases/tag/2026-11-28) · [CSI index provider](https://www.csindex.com.cn/)

## Strategy

The model ranks eligible constituents using four Alpha158-derived factors. It combines centered cross-sectional ranks with the following weights:

| Factor | Definition | Weight |
| --- | --- | ---: |
| `ROC60` | Adjusted close 60 sessions ago divided by current adjusted close | `-1/9` |
| `ROC20` | Adjusted close 20 sessions ago divided by current adjusted close | `-1/9` |
| `RSV60` | Position of the adjusted close within its trailing 60-session high–low range | `+1/9` |
| `STD20` | Standard deviation of trailing 20-session adjusted closes divided by current adjusted close | `-2/3` |

The portfolio holds up to 10 stocks by default. An existing holding stays in the target portfolio while it ranks among the top 60. The simulation accounts for available cash, lot sizes, buy limits, price-limit checks, transaction costs, and slippage. Orders and portfolio positions can differ from the target ranks when a fill is blocked. [Microsoft Qlib Alpha158 definitions](https://github.com/microsoft/qlib/blob/c97a3f1/qlib/contrib/data/loader.py)

Edit [`config/default.yml`](config/default.yml) to change the backtest date range, portfolio size, exit rank, initial capital, or trading costs. The default backtest runs from the first trading session on or after January 1, 2024 through November 27, 2026.

For optional delisting cash settlements, run `Rscript --vanilla run.R path/to/settlements.csv`. The CSV needs `date` in `YYYY-MM-DD` format, `code` such as `SH600000`, and a non-negative `recovery_per_share`. Provide one row per stock.

## Strategy comparison

The same run compares five portfolios and the CSI 300 Total Return Index.

| Strategy | Ranking | Position count |
| --- | --- | ---: |
| Original defensive | Original Alpha158 weights above | 10 |
| Original factors, diversified | Original Alpha158 weights | 20 |
| New factors, diversified | Medium-term momentum, realized low volatility and short-term reversal | 20 |
| Original factors, risk managed | Original Alpha158 weights | 20 / 12 / 8 |
| New factors, risk managed | Same as new factors, diversified | 20 / 12 / 8 |

The new model assigns 35% to adjusted-close momentum from 120 to 20 sessions ago, 20% to momentum from 60 to 5 sessions ago, 35% to low realized volatility of 60 daily returns, and 10% to five-session reversal. It requires all four inputs. The common top-60 exit buffer reduces turnover. Each new position is sized against the full-capacity count. Cash earns zero in the simulation.

The risk overlays use the total return index at the signal close. The default count drops from 20 to 12 if the index closes below its 120-session moving average or the 20-session annualized volatility reaches 25%. It drops to 8 when both conditions apply. Portfolio exposure varies with returns and blocked executions. Parameters live under `comparison` in the YAML.

The default development period is 2024–2025 and the chronological holdout is 2026 through the data cutoff. Candidate selection uses the development period. A candidate qualifies if it beats the original portfolio on both net return and maximum drawdown at standard and doubled costs. Standard-cost Calmar breaks ties among qualifying candidates. The holdout carries over portfolio state and rebases performance at the preceding close. The doubled-cost simulation applies the multiplier to the buy fee, sell fee, and slippage, then recalculates order sizes and fills.

The simulated fills use daily bars with no auction queue or volume participation model. The pinned data import provides no historical ST flag or delisting recovery terms. The optional settlement file allows explicit recoveries rather than stale marks after a terminal event.

## Backtest outputs

The run prints a performance summary and writes these files to `output/defensive/`:

| File | Contents |
| --- | --- |
| `performance.csv` | Strategy and benchmark returns, excess return, drawdowns, trading costs, average turnover, and ending equity |
| `daily.csv` | Daily equity, cash, holdings, NAV, and execution diagnostics |
| `trades.csv` | Simulated fills with signal dates, sides, sizes, and prices |
| `nav.csv` | Strategy and benchmark NAV series, both rebased to 1 |
| `nav.png` | Strategy and benchmark NAV chart |

Open `output/comparison/report.html` in a browser to compare after-cost returns, drawdowns, equity exposure, monthly returns, and factor diagnostics. The report works offline. The same directory contains `performance.csv`, `daily.csv`, `trades.csv`, `monthly.csv`, and `factor_ic.csv`. Factor diagnostics report the Spearman rank correlation between each signed signal and the stock's adjusted return from the following open to the fifth following session's close. This measures predictive association before simulated trading costs.

## License

The project is released under the [MIT License](LICENSE), which includes attribution to Microsoft Qlib for the referenced factor formulas.
