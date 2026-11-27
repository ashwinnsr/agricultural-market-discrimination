# d3_caste_channel_unit_value.R
# Q3: Within a channel, does unit value vary by caste, and does that
# variation itself vary by crop? Descriptive only.

source("00_conventions.R", echo = FALSE)
if (!exists("df_d")) source("d0_crop_selection.R", echo = FALSE)

library(dplyr)
library(tidyr)
library(dunn.test)

cat("\n==============================================================================\n")
cat(" D3: CASTE x CHANNEL x CROP UNIT-VALUE (Q3)\n")
cat("==============================================================================\n")

df3 <- df_d %>%
  filter(!is.na(channel_6cat), !is.na(caste_cat), !is.na(unit_price),
         !is.na(weight), weight > 0)

# ---- Panel A: long cell table ------------------------------------------------
cat("\n[Panel A] Long cell table: crop x channel x caste\n")

panel_a <- df3 %>%
  group_by(crop_unit, channel_6cat, caste_cat) %>%
  summarise(
    n       = n(),
    wmean   = round(wmean(unit_price, weight), 2),
    wmedian = round(wmed(unit_price, weight), 2),
    wsd     = round(wsd(unit_price, weight), 2),
    .groups = "drop"
  ) %>%
  mutate(cell_ok = adequate_cell(n, 30))

# Gap vs General within channel x crop
panel_a <- panel_a %>%
  group_by(crop_unit, channel_6cat) %>%
  mutate(
    gen_mean = wmean[match("General", caste_cat)],
    gap_vs_general_pct = round(100 * (wmean / gen_mean - 1), 1)
  ) %>%
  ungroup()

write.csv(panel_a, file.path(RESULTS_DIR, "d3_cell_long.csv"), row.names = FALSE)
cat("Rows:", nrow(panel_a), "  cells with n<30 flagged:", sum(!panel_a$cell_ok), "\n")
print(as.data.frame(panel_a %>% filter(crop_unit %in% c("Wheat", "Paddy/rice"),
                                      channel_6cat %in% c("Local Trader","APMC Mandi","Govt Procurement","Cooperative/FPO"))),
      row.names = FALSE)

# ---- Panel B: within-state, adequate cells only ------------------------------
cat("\n[Panel B] Within-state cells, n>=30 in both General and marginalised group\n")

panel_b <- df3 %>%
  group_by(crop_unit, state) %>%
  mutate(state_mean = mean(unit_price, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(up_dm = unit_price - state_mean) %>%
  group_by(crop_unit, channel_6cat, caste_cat) %>%
  summarise(n = n(), wmean_dm = wmean(up_dm, weight), .groups = "drop") %>%
  left_join(panel_a %>% distinct(crop_unit, channel_6cat, gen_mean),
            by = c("crop_unit", "channel_6cat")) %>%
  group_by(crop_unit, channel_6cat) %>%
  mutate(
    gen_dm = wmean_dm[match("General", caste_cat)],
    gap_dm_pct = round(100 * (wmean_dm - gen_dm) / gen_mean, 1)
  ) %>%
  ungroup() %>%
  mutate(wmean_dm = round(wmean_dm, 2), gap_dm_pct = round(gap_dm_pct, 1)) %>%
  filter(adequate_cell(n, 30))

write.csv(panel_b, file.path(RESULTS_DIR, "d3_within_state_cells.csv"), row.names = FALSE)
cat("Adequate within-state cells:", nrow(panel_b), "\n")

# ---- Panel C: double gap (descriptive H2 test) ------------------------------
cat("\n[Panel C] Double gap: caste gap in Local Trader minus caste gap in each channel\n")

# For each crop x channel, SC gap vs General; then contrast vs Local Trader
caste_gaps <- panel_a %>%
  filter(caste_cat == "SC") %>%
  select(crop_unit, channel_6cat, n, gap_vs_general_pct) %>%
  rename(sc_gap = gap_vs_general_pct)

double_gap <- caste_gaps %>%
  group_by(crop_unit) %>%
  mutate(
    trader_gap = sc_gap[match("Local Trader", channel_6cat)],
    double_gap = trader_gap - sc_gap
  ) %>%
  ungroup() %>%
  filter(channel_6cat != "Local Trader") %>%
  select(crop_unit, channel_6cat, n, sc_gap, trader_gap, double_gap)

write.csv(double_gap, file.path(RESULTS_DIR, "d3_double_gap.csv"), row.names = FALSE)
print(as.data.frame(double_gap %>% filter(crop_unit %in% c("Wheat", "Paddy/rice"))), row.names = FALSE)

# ---- Tests: within-channel KW by crop x channel -----------------------------
cat("\n[Tests] KW within channel x crop (caste differences)\n")

kw_chan_caste <- df3 %>%
  group_by(crop_unit, channel_6cat) %>%
  filter(n() >= 50, n_distinct(caste_cat) >= 2) %>%
  group_modify(~ {
    kw <- kruskal.test(unit_price ~ caste_cat, data = .x)
    tibble(n = nrow(.x), chi2 = round(kw$statistic, 2), p = round(kw$p.value, 6),
           sig = ifelse(kw$p.value < 0.001, "***", ifelse(kw$p.value < 0.01, "**",
                 ifelse(kw$p.value < 0.05, "*", "n.s."))))
  }) %>%
  ungroup()

write.csv(kw_chan_caste, file.path(RESULTS_DIR, "d3_channel_caste_kw.csv"), row.names = FALSE)
print(as.data.frame(kw_chan_caste %>% filter(crop_unit %in% c("Wheat", "Paddy/rice"))), row.names = FALSE)

cat(sprintf("\n[OK] D3 outputs saved to %s/d3_*.csv\n", RESULTS_DIR))
