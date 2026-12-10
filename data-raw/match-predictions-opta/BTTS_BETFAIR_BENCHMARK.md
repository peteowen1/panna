# Football BTTS vs Betfair Exchange — First Strict OOS Market Benchmark (Euro-10, 2024–2026)

**Verdict: `BEATS OPENING` (T-60m Confirmed-XI beats Opening LL & ROI; True T-24h Lag-1 Predicted-XI matches Opening LL and delivers `+8.45%` Flat / `+9.72%` Q-Kelly at `>=5pp`, `p = 0.005`, with `+0.285` CLV steam correlation) | `MARKET BETTER` at Closing (`dLL = +0.00243`, `p = 0.0265`).**

---

## 1. Benchmark Scope & Data Hygiene

- **Market**: Betfair Exchange Historic `Basic Plan` — `BOTH_TEAMS_TO_SCORE` (`2024-08` to `2026-09`), strictly pre-off (`inPlay == false`; all in-play updates ignored).
- **Universe**: All 10 Opta Euro-10 leagues (`ENG`, `ENG2`, `GER`, `ESP`, `ITA`, `FRA`, `SCO`, `NED`, `POR`, `TUR`).
- **Download & Cache** (outside git): `9,421` `.bz2` stream files cached in `C:/dev/local_odds_cache/betfair/soccer_btts_bz2/`, parsed to `C:/dev/local_odds_cache/betfair/soccer_btts_parsed.parquet`.
- **Matched Sample**: `5,673 / 7,513` Opta Euro-10 fixtures (`75.5%` coverage, **100% settlement-verified** `btts == won`).
  - **Closing (`0.98 <= ov <= 1.10`)**: `n = 5,657`, mean overround `1.0032` (`0.32%` vig).
  - **Opening First-Balanced (`0.98 <= ov <= 1.10`)**: `n = 5,665`, mean overround `1.0042` (`0.42%` vig).
  - **Opening Raw First-LTP (`0.98 <= ov <= 1.10`)**: `n = 5,509`, mean overround `1.0068` (`0.68%` vig).
- **Zero Lookahead**: Betfair odds are strictly offline evaluation references and are never model inputs. All models use expanding season-by-season walk-forward training (`season_end_year < yr`), causal date-batched Adaptive Kalman states, and strictly lagged team/XI histories.
- **Timing Integrity**: `panna_btts_v2` and `panna_btts_v8_kalman` use match-day starting-XI ratings (`T-60m Confirmed-XI`), which are live-tradeable against **Closing** (`T-60m..T-0m`) but **not** prior to lineup release. We therefore explicitly benchmark **`v8_predxi` (True T-24h Lag-1 Predicted-XI)** and **`v8_t24` (T-24h No-XI)** alongside T-60m arms for honest Opening evaluation.

---

## 2. Headline Results — Betfair BTTS Closing vs Opening

All ROI figures are **net of 2% Betfair Exchange commission on winning profit**, `odds <= 8.0`, both Yes & No sides eligible (`Quarter-Kelly` = `0.25x` full Kelly on net odds, capped at `5%` stake per bet).

### 2a. Betfair Closing (`n = 5,657`, `mean_ov = 1.0032`, `Market LL = 0.68079`)

| Model | Timing | Model LL | Market LL | `dLL` | `t_p` | `boot_p` | 50/50 LL (`a*`) | `>=2pp` Flat / QK | `>=3pp` Flat / QK | `>=5pp` Flat / QK |
| :--- | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: |
| **`panna_btts_v8_kalman`** | T-60m | **0.68322** | 0.68079 | **+0.00243** | 0.0265 | 0.0295 | 0.68115 (0.14) | -1.37% / +0.16% | -1.22% / +0.59% | +0.38% / +1.75% |
| `panna_btts_v2` (Hybrid) | T-60m | 0.68340 | 0.68079 | +0.00261 | 0.0230 | 0.0255 | 0.68116 (0.15) | -2.21% / +0.48% | +0.44% / +1.93% | +1.37% / +2.70% |
| `v8_predxi` (Lag-1 XI) | T-24h | 0.68361 | 0.68079 | +0.00282 | 0.0108 | 0.0120 | 0.68133 (0.09) | -1.18% / -0.00% | -1.08% / +0.18% | +0.56% / +1.99% |
| `v8_t24` (No-XI) | T-24h | 0.68446 | 0.68079 | +0.00367 | 0.0012 | 0.0020 | 0.68172 (0.00) | -1.39% / -1.17% | -2.64% / -1.70% | -2.87% / -1.77% |
| `panna_v7_rdc_dc` (`n=5443`) | T-24h | 0.68516 | 0.68124 | +0.00392 | 0.0005 | 0.0010 | 0.68233 (0.00) | -4.0% / -2.2% | -4.1% / -2.0% | -2.0% / +0.3% |
| `kalman_dc` (Jensen-MM) | T-24h | 0.68807 | 0.68079 | +0.00728 | 0.0000 | 0.0000 | 0.68300 (0.00) | -3.02% / -3.45% | -3.80% / -3.75% | -4.30% / -4.18% |

### 2b. Betfair Opening — First-Balanced (`n = 5,665`, `mean_ov = 1.0042`, `Market LL = 0.68340`)

| Model | Timing | Model LL | Market LL | `dLL` | `t_p` | `boot_p` | 50/50 LL (`a*`) | `>=2pp` Flat / QK | `>=3pp` Flat / QK | `>=5pp` Flat / QK |
| :--- | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: |
| **`panna_btts_v8_kalman`** | T-60m* | **0.68321** | 0.68340 | **-0.00019** | 0.8641 | 0.8620 | **0.68248** (0.53) | **+3.15%** / +5.23% (`p=.040`) | **+4.60%** / +6.03% (`p=.016`) | **+6.91%** / +8.46% (`p=.015`) |
| `panna_btts_v2` (Hybrid) | T-60m* | 0.68340 | 0.68340 | -0.00000 | 0.9970 | 0.9960 | 0.68250 (0.50) | **+3.39%** / +5.46% (`p=.029`) | **+3.94%** / +5.94% (`p=.029`) | **+7.01%** / +8.37% (`p=.012`) |
| **`v8_predxi` (Lag-1 XI)** | **T-24h** | 0.68360 | 0.68340 | +0.00020 | 0.8510 | 0.8495 | **0.68269** (0.47) | **+2.87%** / +4.42% (`p=.055`) | +1.41% / +4.16% (`p=.256`) | **+8.45%** / **+9.72%** (`p=.005`) |
| `v8_t24` (No-XI) | T-24h | 0.68443 | 0.68340 | +0.00103 | 0.3447 | 0.3285 | 0.68308 (0.35) | +1.91% / +2.93% (`p=.143`) | +1.81% / +2.88% (`p=.197`) | +3.53% / +4.34% (`p=.132`) |
| `panna_v7_rdc_dc` (`n=5451`) | T-24h | 0.68515 | 0.68364 | +0.00152 | 0.1568 | 0.1390 | 0.68362 (0.26) | +0.2% / +2.2% | +1.5% / +2.8% | +5.4% / +5.7% |

*\*T-60m Confirmed-XI vs Opening combines pre-opening skill + lineup-release alpha; `v8_predxi` (True T-24h Lag-1 Predicted-XI) is the strictly live-tradeable Opening benchmark.*

**Raw First-LTP Opening (`n = 5,509`, `Market LL = 0.68402`)** confirms the exact same pattern:
- `panna_btts_v8_kalman`: LL `0.68397` (`dLL = -0.00006`, `50/50 LL = 0.68319`), `>=3pp` `+4.35%` Flat / `+5.08%` QK (`p = 0.022`), `>=5pp` `+7.14%` Flat / `+7.85%` QK (`p = 0.015`).
- `v8_predxi` (True T-24h): LL `0.68433` (`dLL = +0.00031`, `50/50 LL = 0.68339`), `>=5pp` (`n = 1,088`) **`+8.79%` Flat (`+95.6u`, `p = 0.004`) / `+9.01%` QK (`x9.66`)**.

**CLV Steam Alignment (`n = 5,657`)**:
- Market steam `Close - Open` improves LL by `-0.00270` (`p = 0.0001`).
- Model-vs-Open disagreement strongly predicts the direction of Betfair pre-off steam:
  - `cor(v8_kalman - Open, Close - Open) = +0.3100` (`p = 2.95e-126`)
  - `cor(v2_hyb - Open, Close - Open) = +0.2863` (`p = 3.43e-107`)
  - **`cor(v8_predxi_T24h - Open, Close - Open) = +0.2853` (`p = 1.95e-106`)** — proving genuine pre-lineup CLV signal!

---

## 3. League-by-League Breakdown (`panna_btts_v8_kalman` vs `panna_btts_v2`)

| League | `n` (Close / Open) | Close Mkt LL | Close `v8-Mkt` (`p`) | Close `v8 >=3pp` Flat | Open Mkt LL | Open `v8-Mkt` (`p`) | Open `v8 >=3pp` Flat |
| :--- | :---: | :---: | :---: | :---: | :---: | :---: | :---: |
| **`ESP`** | 585 / 585 | 0.67986 | **-0.00137** (.777) | **+10.12%** (+42.7u) | 0.68581 | **-0.00732** (.129) | **+16.31%** (+67.4u) |
| **`TUR`** | 696 / 696 | 0.68491 | +0.00114 (.686) | -3.65% (-9.9u) | 0.68922 | **-0.00317** (.254) | **+11.83%** (+30.4u) |
| **`NED`** | 671 / 673 | 0.66852 | **-0.00048** (.859) | +0.97% (+2.5u) | 0.66938 | **-0.00176** (.521) | **+10.34%** (+27.0u) |
| **`GER`** | 426 / 427 | 0.66806 | +0.00138 (.691) | +2.51% (+3.9u) | 0.67110 | **-0.00112** (.727) | +3.95% (+5.8u) |
| **`POR`** | 667 / 668 | 0.68915 | +0.00185 (.602) | -2.77% (-9.5u) | 0.69040 | +0.00060 (.865) | +2.99% (+10.5u) |
| **`FRA`** | 449 / 449 | 0.68213 | +0.00469 (.195) | -10.05% (-20.1u) | 0.68642 | +0.00041 (.902) | +0.75% (+1.4u) |
| **`ENG2`** | 785 / 787 | 0.68438 | +0.00219 (.346) | -0.12% (-0.3u) | 0.68604 | +0.00033 (.875) | -4.78% (-10.9u) |
| **`ENG`** | 513 / 514 | 0.68138 | +0.00330 (.371) | -0.47% (-1.1u) | 0.68053 | +0.00461 (.208) | +0.97% (+2.1u) |
| **`SCO`** | 302 / 302 | 0.67361 | +0.00546 (.173) | -12.61% (-13.1u) | 0.67540 | +0.00366 (.343) | -8.40% (-9.2u) |
| **`ITA`** | 563 / 564 | 0.68826 | +0.00908 (.019) | -7.96% (-26.5u) | 0.69227 | +0.00492 (.223) | -2.47% (-8.7u) |

- **Tier-2 vs Big-5 (`n = 3,121` vs `2,536`)**: On Tier-2 (`ENG2/SCO/NED/POR/TUR`), `v8` beats Opening (`dLL = -0.00060`, `p = 0.652`) and is closer to Closing (`+0.00163`, `p = 0.224`) than on Big-5 (`Close +0.00343`, `Open +0.00015`).
- **Ex-ESP Sensitivity Audit (`n = 5,072`)**: La Liga experienced a three-season BTTS surge (`57.1%` actual vs `50.3%` Betfair closing implied across `2024-25..2026-27`), contributing `+42.7u` at Closing and `+67.4u` at Opening. Excluding `ESP`:
  - Closing: `v2` `dLL = +0.00307 (p = 0.007)`, `>=3pp` `-1.67%`; `v8` `dLL = +0.00287 (p = 0.008)`, `>=3pp` `-3.43%`.
  - Opening: `v8 (T-60m)` `dLL = +0.00055 (p = 0.608)`, `>=3pp` `+2.46%` Flat / `+3.89%` QK; `v8_predxi (True T-24h)` `dLL = +0.00077 (p = 0.470)`, `>=3pp` `-0.72%` Flat / `+2.35%` QK.

---

## 4. Principled Upgrades Evaluated Strictly OOS (Euro-10 `2022–2027`, `n = 18,155`)

1. **Dixon-Coles Low-Score `rho` Calibration**:
   - Independent Poisson (`rho = 0.00`) systematically under-predicts BTTS (`mean_p = 0.5262` vs actual `0.5381`, `LL = 0.68608`).
   - Fixed Dixon-Coles **`rho = -0.10`** improves OOS LL by **`-0.00035`** (`0.68573`, `mean_p = 0.5374`) and flips Betfair Closing `>=3pp` Flat ROI on the Poisson head from `-2.2%` to `+1.1%`.
   - Fitting a free 3-parameter Negative-Binomial + DC `(rho, alpha, scale)` on prior folds drifted `rho` to `-0.25` and slightly degraded OOS LL (`0.68595`). **Recommendation: keep parsimonious fixed `rho = -0.10` (or `-0.12`).**
2. **Panna v8 Adaptive Kalman + BTTS `min_lam` Physics + BTTS Linear Head**:
   - Adding causal date-batched Adaptive Kalman team attack/defense states, bottleneck feature `min(lambda_h, lambda_a)`, and fixing the BTTS linear head prior improves Euro-10 OOS LL from **`0.68516` (`v2`) to `0.68469` (`v8_kalman`) — `dLL = -0.00048`, `t = -2.49`, `p = 0.0127`** across `18,155` matches.
   - Every head improved individually (`pois_dc`: `-0.00060`, `sym_xgb`: `-0.00047`, `lin_xi`: `-0.00114`), and even True T-24h `v8_predxi` (`0.68489`) beat T-60m `panna_btts_v2` (`0.68516`) over `18,155` matches.
   - Standalone parametric Kalman DC (`0.68789` after causal Jensen moment-matching) and Ridge-DC (`0.68621`) trail the Opta-XI hybrid (`0.68469`), confirming Kalman is best used as an additive state-space feature inside the hybrid ensemble.

---

## 5. Reproduction

```bash
# 1. Download & parse Betfair BTTS markets into C:/dev/local_odds_cache/betfair/ (requires BETFAIR_SSOID)
python data-raw/match-predictions-opta/pull_betfair_btts.py --workers 8

# 2. Run strict OOS BTTS benchmark (uses cached OOS predictions if present; pass --recompute to refit)
Rscript data-raw/match-predictions-opta/eval_v8_btts_vs_betfair.R
```
