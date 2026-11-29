# CSI 300 Multi-Factor Stock Selection

An R backtest for a long-only defensive equity strategy. It ranks historical CSI 300 constituents at each trading day's close, simulates orders at the next session's opening auction, and compares portfolio performance with the CSI 300 Total Return Index (H00300).

## Quick start

Use R 4.3.3 (the version in `renv.lock`), `curl`, `tar`, and either `sha256sum` or `shasum`. From the project root, run:

```sh
Rscript --vanilla scripts/install_dependencies.R
Rscript --vanilla scripts/pull_data.R
Rscript --vanilla run.R
```

The installer restores the locked packages into `.library/`. The data script downloads and verifies a pinned Qlib archive (about 573 MB) containing daily prices, the exchange calendar, and historical CSI 300 membership. It fetches benchmark levels from the China Securities Index website. For a predownloaded copy of the same archive, pass its path to `scripts/pull_data.R`. The benchmark download still runs if the local benchmark CSV is missing. [Qlib data release](https://github.com/chenditc/investment_data/releases/tag/2026-11-28) · [CSI index provider](https://www.csindex.com.cn/)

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

## Backtest outputs

The run prints a performance summary and writes these files to `output/defensive/`:

| File | Contents |
| --- | --- |
| `performance.csv` | Strategy and benchmark returns, excess return, drawdowns, trading costs, average turnover, and ending equity |
| `daily.csv` | Daily equity, cash, holdings, NAV, and execution diagnostics |
| `trades.csv` | Simulated fills with signal dates, sides, sizes, and prices |
| `nav.csv` | Strategy and benchmark NAV series, both rebased to 1 |
| `nav.png` | Strategy and benchmark NAV chart |

## License

The project is released under the [MIT License](LICENSE), which includes attribution to Microsoft Qlib for the referenced factor formulas.
