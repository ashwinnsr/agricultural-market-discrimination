# d1_channel_unit_value.R
# Q1: Is there unit-value variation across market channels, by crop?
# Descriptive only. No causal claim.

source("00_conventions.R", echo = FALSE)
if (!exists("df_d")) source("d0_crop_selection.R", echo = FALSE)

library(dplyr)
library(tidyr)
library(dunn.test)

cat("\n==============================================================================\n")
cat(" D1: CHANNEL x CROP UNIT-VALUE VARIATION (Q1)\n")
cat("==============================================================================\n")

df1 <- df_d %>%
  filter(!is.na(channel_6cat), !is.na(unit_price), !is.na(weight), weight > 0)

# ---- Panel A: channel x crop unit-value distribution -------------------------
cat("\n[Panel A] Channel x crop unit-value distribution (survey-weighted)\n")

panel_a <- df1 %>%
  group_by(crop_unit, channel_6cat) %>%
  summarise(
    n            = n(),
    wmean        = round(wmean(unit_price, weight), 2),
    wmedian      = round(wmed(unit_price, weight), 2),
    p10          = round(wquant(unit_price, weight, 0.10), 2),
    p90          = round(wquant(unit_price, weight, 0.90), 2),
    wsd          = round(wsd(unit_price, weight), 2),
    cv_pct       = round(100 * wsd(unit_price, weight) / wmean(unit_price, weight), 1),
    iqr          = round(wquant(unit_price, weight, 0.75) - wquant(unit_price, weight, 0.25), 2),
    .groups      = "drop"
  ) %>%
  mutate(cell_ok = adequate_cell(n, 30))

print(as.data.frame(panel_a %>% filter(crop_unit %in% c("Wheat", "Paddy/rice"))), row.names = FALSE)
write.csv(panel_a, file.path(RESULTS_DIR, "d1_channel_crop_unitvalue.csv"), row.names = FALSE)

# ---- Panel B: channel gap vs Local Trader (unconditional) -------------------
cat("\n[Panel B] Channel gap vs Local Trader, by crop (unconditional)\n")

panel_b <- panel_a %>%
  group_by(crop_unit) %>%
  mutate(
    trader_mean = wmean[match("Local Trader", channel_6cat)],
    gap_vs_trader_pct = round(100 * (wmean / trader_mean - 1), 1)
  ) %>%
  ungroup() %>%
  select(crop_unit, channel_6cat, n, wmean, gap_vs_trader_pct)

write.csv(panel_b, file.path(RESULTS_DIR, "d1_channel_gap_vs_trader.csv"), row.names = FALSE)
print(as.data.frame(panel_b %>% filter(crop_unit %in% c("Wheat", "Paddy/rice"))), row.names = FALSE)

# ---- Panel C: within-state demeaned gap -------------------------------------
cat("\n[Panel C] Channel gap vs Local Trader, within-state demeaned\n")

# Raw trader mean per crop (denominator for the percentage gap)
trader_raw <- df1 %>%
  filter(channel_6cat == "Local Trader") %>%
  group_by(crop_unit) %>%
  summarise(trader_raw_mean = wmean(unit_price, weight), .groups = "drop")

panel_c <- df1 %>%
  group_by(crop_unit, state) %>%
  mutate(state_mean = mean(unit_price, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(unit_price_dm = unit_price - state_mean) %>%
  group_by(crop_unit, channel_6cat) %>%
  summarise(n = n(), wmean_dm = wmean(unit_price_dm, weight), .groups = "drop") %>%
  left_join(trader_raw, by = "crop_unit") %>%
  group_by(crop_unit) %>%
  mutate(
    trader_dm  = wmean_dm[match("Local Trader", channel_6cat)],
    gap_dm_pct = round(100 * (wmean_dm - trader_dm) / trader_raw_mean, 1)
  ) %>%
  ungroup() %>%
  mutate(wmean_dm = round(wmean_dm, 2), gap_dm_pct = round(gap_dm_pct, 1))

write.csv(panel_c, file.path(RESULTS_DIR, "d1_channel_gap_within_state.csv"), row.names = FALSE)
print(as.data.frame(panel_c %>% filter(crop_unit %in% c("Wheat", "Paddy/rice"))), row.names = FALSE)

# ---- Panel D: overlap of channel distributions ------------------------------
cat("\n[Panel D] Share of Local-Trader sales inside the APMC IQR (comparability check)\n")

panel_d <- df1 %>%
  filter(channel_6cat %in% c("Local Trader", "APMC Mandi")) %>%
  group_by(crop_unit) %>%
  summarise(
    q25_apmc = wquant(unit_price[channel_6cat == "APMC Mandi"], weight[channel_6cat == "APMC Mandi"], 0.25),
    q75_apmc = wquant(unit_price[channel_6cat == "APMC Mandi"], weight[channel_6cat == "APMC Mandi"], 0.75),
    .groups = "drop"
  )

# share of trader sales inside APMC IQR
panel_d2 <- df1 %>%
  filter(channel_6cat == "Local Trader") %>%
  left_join(panel_d, by = "crop_unit") %>%
  mutate(in_apmc_iqr = unit_price >= q25_apmc & unit_price <= q75_apmc) %>%
  group_by(crop_unit) %>%
  summarise(
    n_trader = n(),
    pct_trader_in_apmc_iqr = round(wpct(in_apmc_iqr, weight), 1),
    .groups = "drop"
  )

write.csv(panel_d2, file.path(RESULTS_DIR, "d1_channel_overlap.csv"), row.names = FALSE)
print(as.data.frame(panel_d2))

# ---- Tests: KW across channels within crop + Dunn ----------------------------
cat("\n[Tests] Kruskal-Wallis across channels, by crop; Dunn vs Local Trader (BH)\n")

kw_chan <- lapply(levels(df1$crop_unit), function(cu) {
  d <- df1 %>% filter(crop_unit == cu, !is.na(unit_price), !is.na(channel_6cat))
  if (nrow(d) < 50 || n_distinct(d$channel_6cat) < 2) return(NULL)
  kw <- kruskal.test(unit_price ~ channel_6cat, data = d)
  data.frame(crop_unit = cu, n = nrow(d), n_channels = n_distinct(d$channel_6cat),
             chi2 = round(kw$statistic, 2), p = round(kw$p.value, 6),
             sig = ifelse(kw$p.value < 0.001, "***", ifelse(kw$p.value < 0.01, "**",
                   ifelse(kw$p.value < 0.05, "*", "n.s."))))
}) %>% bind_rows()

write.csv(kw_chan, file.path(RESULTS_DIR, "d1_channel_kw.csv"), row.names = FALSE)
print(as.data.frame(kw_chan), row.names = FALSE)

cat(sprintf("\n[OK] D1 outputs saved to %s/d1_*.csv\n", RESULTS_DIR))
