# d4_caste_channel_access.R  (T4)  -- table (c)
# Caste x channel access for Paddy and Wheat: household reach by caste.
#
# DEFAULT: by visit (Visit 1 = ref. Jul-Dec 2018; Visit 2 = ref. Jan-Jun 2019).
# Within a crop x visit a household makes one major disposal, so channel shares
# within a caste sum to 100. The pooled (visit-collapsed) panel is retained as
# an appendix; it is non-exclusive because a household can use different
# channels in the two visits.
source("00_conventions.R", echo = FALSE)
if (!exists("df_pw")) source("d0_sample.R", echo = FALSE)

cat("\n==============================================================================\n")
cat(" T4: CASTE x CHANNEL ACCESS (Paddy + Wheat)\n")
cat("==============================================================================\n")

hh_w <- df_pw %>%
  group_by(crop_unit, hh_id) %>%
  summarise(hh_w = dplyr::first(hh_eff[!is.na(hh_eff)]), .groups = "drop")

build_access <- function(d, visit_label) {
  d <- d %>% left_join(hh_w, by = c("crop_unit", "hh_id"))

  cells <- d %>%
    group_by(crop_unit, caste_cat, channel_grp3) %>%
    summarise(n_hh = n_distinct(hh_id), n_fsu = n_distinct(fsu_id),
              hh_wtd = sum(hh_w, na.rm = TRUE), .groups = "drop")

  caste_tot <- d %>%
    distinct(crop_unit, hh_id, caste_cat, hh_w) %>%
    group_by(crop_unit, caste_cat) %>%
    summarise(n_hh_caste = n_distinct(hh_id),
              hh_wtd_caste = sum(hh_w, na.rm = TRUE), .groups = "drop")

  chan_tot <- d %>%
    distinct(crop_unit, hh_id, channel_grp3, hh_w) %>%
    group_by(crop_unit, channel_grp3) %>%
    summarise(n_hh_chan = n_distinct(hh_id),
              hh_wtd_chan = sum(hh_w, na.rm = TRUE), .groups = "drop")

  grand <- d %>%
    distinct(crop_unit, hh_id, hh_w) %>%
    group_by(crop_unit) %>%
    summarise(n_hh_total = n_distinct(hh_id),
              hh_wtd_total = sum(hh_w, na.rm = TRUE), .groups = "drop")

  out_cells <- cells %>%
    left_join(caste_tot, by = c("crop_unit", "caste_cat")) %>%
    left_join(chan_tot,  by = c("crop_unit", "channel_grp3")) %>%
    left_join(grand,     by = "crop_unit") %>%
    mutate(
      pct_of_caste_hh   = round(100 * n_hh / n_hh_caste, 2),
      pct_of_channel_hh = round(100 * n_hh / n_hh_chan, 2),
      pct_wtd_of_caste  = round(100 * hh_wtd / hh_wtd_caste, 2),
      flag_n30 = n_hh < 30,
      row_type = "cell"
    )

  out_caste <- caste_tot %>%
    left_join(grand, by = "crop_unit") %>%
    mutate(channel_grp3 = "All channels", n_hh = n_hh_caste, hh_wtd = hh_wtd_caste,
           pct_of_caste_hh = 100,
           pct_of_channel_hh = round(100 * n_hh_caste / n_hh_total, 2),
           pct_wtd_of_caste = 100, flag_n30 = n_hh_caste < 30,
           row_type = "caste_total", n_fsu = NA_integer_,
           n_hh_chan = NA_integer_, hh_wtd_chan = NA_real_)

  out_chan <- chan_tot %>%
    left_join(grand, by = "crop_unit") %>%
    mutate(caste_cat = "All castes", n_hh = n_hh_chan, hh_wtd = hh_wtd_chan,
           pct_of_caste_hh = round(100 * n_hh_chan / n_hh_total, 2),
           pct_of_channel_hh = 100,
           pct_wtd_of_caste = round(100 * hh_wtd_chan / hh_wtd_total, 2),
           flag_n30 = n_hh_chan < 30, row_type = "channel_total",
           n_fsu = NA_integer_, n_hh_caste = NA_integer_, hh_wtd_caste = NA_real_)

  out_grand <- grand %>%
    mutate(caste_cat = "All castes", channel_grp3 = "All channels",
           n_hh = n_hh_total, hh_wtd = hh_wtd_total,
           pct_of_caste_hh = 100, pct_of_channel_hh = 100, pct_wtd_of_caste = 100,
           flag_n30 = FALSE, row_type = "grand_total", n_fsu = NA_integer_,
           n_hh_caste = NA_integer_, hh_wtd_caste = NA_real_,
           n_hh_chan = NA_integer_, hh_wtd_chan = NA_real_)

  bind_rows(out_cells, out_caste, out_chan, out_grand) %>%
    mutate(visit = visit_label)
}

cols <- c("visit", "row_type", "crop_unit", "caste_cat", "channel_grp3",
          "n_hh", "n_fsu", "n_hh_caste", "n_hh_chan", "n_hh_total",
          "hh_wtd", "hh_wtd_caste", "hh_wtd_chan", "hh_wtd_total",
          "pct_of_caste_hh", "pct_of_channel_hh", "pct_wtd_of_caste", "flag_n30")

# ---- By visit (default) ------------------------------------------------------
by_visit <- df_pw %>%
  distinct(crop_unit, visit, hh_id, caste_cat, channel_grp3, fsu_id) %>%
  group_split(visit) %>%
  lapply(function(d) build_access(d, as.character(d$visit[1]))) %>%
  bind_rows()

# ---- Pooled appendix ---------------------------------------------------------
pooled <- df_pw %>%
  distinct(crop_unit, hh_id, caste_cat, channel_grp3, fsu_id) %>%
  build_access("Pooled")

t4_all <- bind_rows(by_visit, pooled) %>% select(any_of(cols)) %>%
  mutate(caste_cat = as.character(caste_cat),
         channel_grp3 = as.character(channel_grp3))

write.csv(t4_all, file.path(RESULTS_DIR, "d4_caste_channel_access.csv"), row.names = FALSE)
cat(sprintf("\n[OK] T4 saved: %d rows -> d4_caste_channel_access.csv (by visit + pooled)\n",
            nrow(t4_all)))

cat("\nWeighted channel share of selling households, by caste and visit:\n")
print(as.data.frame(
  t4_all %>% filter(row_type == "cell") %>%
    select(visit, crop_unit, caste_cat, channel_grp3, pct_wtd_of_caste, n_hh) %>%
    tidyr::pivot_wider(names_from = channel_grp3, values_from = pct_wtd_of_caste)
))
