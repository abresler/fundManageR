# fundManageR News

## Unreleased (0.5.04)

### TradingView field names

- **`tv_metrics_data()`, `tv_metric_query()` and `generate_tv_bond_query()`** request TradingView's current field names. The vendor had retired 18 defaults, which came back empty with no error. Output now includes `dividend_ex_date_recent`, `dividend_ex_date_upcoming`, `dividend_amount_*`, `dividend_payment_date_*`, `premarket_change`, `premarket_change_abs`, `debt_to_asset_fq`, `gross_margin_ttm` and `price_earnings_growth_ttm`. Seven names with no working replacement were dropped: `yield_recent`, `yield_upcoming` (use `dividends_yield`), `cash_ratio`, `total_capital`, `preferred_dividends`, `long_term_capital` and `expected_annual_dividends`.

### Unified securities

- **`get_unified_securities()`** now fills columns that were empty for every equity: `price_open`, `price_high`, `price_low`, `amount_change`, `ratio_pe_forward` (price over forecast EPS for the next fiscal year), `date_52w_high` and `date_52w_low` (exchange-local dates). Government bonds now carry `name_country`; euro-area bonds read `Euro Area`. `price_bid` and `price_ask` stay empty for equities because TradingView does not publish them. Every asset class now has `price_open`, `price_high` and `price_low`, and every class except `coin` has `amount_change`.

### Observability

- **`with_telemetry()`** — wrap any data-fetcher to emit a JSONL row per call (timestamp, function, row count, duration, success, error, args hash). Companion `read_telemetry()` and `summarize_telemetry()` for retros and per-function IRR audits. Opt-out via `options(fundManageR.telemetry = FALSE)`.

### Jurisdiction risk (already shipped — surfacing)

- **`flag_fund_jurisdictions(data)`** is the canonical column-lift for any tibble carrying a fund-incorporation or counterparty-jurisdiction column. Auto-detects from `location_fund_incorporation`, `name_jurisdiction`, `country_office_primary`, and friends. Appends `rating_jurisdiction_risk` (0-100) and `flag_jurisdiction_risk` (CLEAR/WATCH/CAUTION/HIGH/CRITICAL).
- **`dictionary_jurisdiction_risk()`** returns the underlying Bayesian-composed risk table sourced from FATF + EU Council + TJN FSI + OFAC. Use this directly for filtering or joining at scale.

Pattern:
```r
adv_managers_filings(crd_ids = 156663, section_names = "Private Fund Reporting") %>%
  flag_fund_jurisdictions() %>%
  dplyr::filter(flag_jurisdiction_risk %in% c("HIGH", "CRITICAL"))
```
