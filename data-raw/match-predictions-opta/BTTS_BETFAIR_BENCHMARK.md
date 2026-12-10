# Football BTTS vs Betfair Exchange: Clean As-Of OOS Market Benchmark (Euro-10, 2024-2026)

**Verdict: `MARKET BETTER` at Closing (`T-60m dLL = +0.00320`, 95% CI `[+0.00100, +0.00539]`, `p = 0.006`; `T-24h dLL = +0.00347`, 95% CI `[+0.00125, +0.00565]`, `p = 0.002`) | `WITHIN NOISE` at Opening (`True T-24h Lag-1 Pred-XI dLL = +0.00085`, 95% CI `[-0.00146, +0.00299]`, `p = 0.461`, `>=3pp` Net ROI `+1.63%`, 95% CI `[-2.36%, +5.74%]`).**

> **2026-12-10 Forensic Leak Update:** Previous BTTS numbers in this document (`0.68340` v2 / `0.68322` v8 and the earlier `"BEATS OPENING"` headline) were generated from a stale `2026-09-10` `02_team_ratings.rds` cache that predated the R005/R017 as-of rating fix, and also scored T-60m Confirmed-XI against Opening odds (lookahead). All figures below use the rebuilt strictly as-of (`< match_date`) dataset and enforce timing integrity: T-60m Confirmed-XI is benchmarked strictly against Closing, and Opening is benchmarked strictly against True T-24h Lag-1 Predicted-XI. See `docs/reviews/FOOTBALL-LEAK-AUDIT-2026-12-10.md`.

---

## 1. Benchmark Scope & Data Hygiene

- **Market**: Betfair Exchange Historic `Basic Plan`: `BOTH_TEAMS_TO_SCORE` (`2024-08` to `2026-09`), strictly pre-off (`inPlay == false`; all in-play updates ignored).
- **Universe**: All 10 Opta Euro-10 leagues (`ENG`, `ENG2`, `GER`, `ESP`, `ITA`, `FRA`, `SCO`, `NED`, `POR`, `TUR`).
- **Cache** (outside git): `9,421` `.bz2` stream files cached in `C:/dev/local_odds_cache/betfair/soccer_btts_bz2/`, parsed to `C:/dev/local_odds_cache/betfair/soccer_btts_parsed.parquet`.
- **Matched Sample** (100% settlement-verified `btts == won`):
  - **Closing (`0.98 <= ov <= 1.10`)**: `n = 5,656`.
  - **Opening First-Balanced (`0.98 <= ov <= 1.10`)**: `n = 5,664`.
- **Zero Lookahead**: Betfair odds are strictly offline evaluation references and are never model inputs. All upstream player ratings (`career_panna_asof`, weekly EPR `< match_date`, weekly PSR `< match_date`, previous-season SPM) and rolling features are strictly causal.
- **Timing Integrity**: T-60m Confirmed-XI arms are evaluated strictly against **Closing** prices (`T-60m..T-0m`). **Opening** prices are evaluated strictly against **True T-24h Lag-1 Predicted-XI** (trained and scored on lagged XI features).

---

## 2. Clean As-Of Headline Results (2% Exchange Commission, Cap <= $8.0, B = 2,000 Bootstrap)

| Market Reference | Model Arm | Timing | `n` | Model LL | Market LL | `dLL` | 95% CI (`dLL`) | `p` | `>=3pp` Bets | `>=3pp` Net ROI | 95% CI (ROI) |
| :--- | :--- | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: |
| Betfair Closing | `btts_v2` Hybrid | T-60m | 5,656 | 0.68413 | 0.68092 | +0.00320 | [+0.00100, +0.00539] | 0.006 | 2,744 | -0.90% | [-4.74%, +3.26%] |
| Betfair Closing | `btts_v2_predxi` | T-24h | 5,656 | 0.68440 | 0.68092 | +0.00347 | [+0.00125, +0.00565] | 0.002 | 2,715 | -2.58% | [-6.66%, +1.77%] |
| Betfair Opening (First-Bal) | `btts_v2_predxi` | T-24h | 5,664 | 0.68439 | 0.68354 | +0.00085 | [-0.00146, +0.00299] | 0.461 | 2,625 | +1.63% | [-2.36%, +5.74%] |

Notes:
- At Closing, Betfair Exchange beats both T-60m and T-24h arms by `+0.00320` to `+0.00347` LL (`p <= 0.006`), and flat `>=3pp` Net ROI is negative (`-0.90%` and `-2.58%`).
- At Opening (First-Balanced), True T-24h Lag-1 Predicted-XI is statistically indistinguishable from the opening price (`dLL = +0.00085`, `p = 0.461`; `>=3pp` Net ROI `+1.63%`, `p = 0.416`).
- Do NOT cite T-60m Confirmed-XI vs Opening as a live-tradeable edge (lineups are unknown at Opening).

---

## 3. Reproduction

```bash
# 1. Ensure step 02-04 caches are built with the R005/R017 as-of stamp (no pre-2026-10 stale cache).
# 2. Download & parse Betfair BTTS markets into C:/dev/local_odds_cache/betfair/ (requires BETFAIR_SSOID).
python data-raw/match-predictions-opta/pull_betfair_btts.py --workers 8

# 3. Run strict OOS BTTS benchmark (Opening panel restricted to T-24h arms only).
Rscript data-raw/match-predictions-opta/eval_v8_btts_vs_betfair.R --recompute
```
