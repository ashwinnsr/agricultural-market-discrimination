# d6_uncertainty.R  (T6)  -- design-based intervals for T4 and T5
#
# Rebuilt inference:
#   * ONE survey design per crop, built on the full crop sample.
#   * Domains (channel, visit) are handled with subset()/svyby on that design,
#     never by re-building svydesign() on a subset.
#   * Unit-value gaps come from svyglm(log(unit_price) ~ caste * channel),
#     read with svycontrast, so the denominator's sampling error is included.
#   * Cell intervals use PSU-based degrees of freedom, not a global 1,588.
#   * The triage verdict is computed from the estimates, never typed.
source("00_conventions.R", echo = FALSE)
if (!exists("df_pw")) source("d0_sample.R", echo = FALSE)

cat("\n==============================================================================\n")
cat(" T6: DESIGN-BASED UNCERTAINTY (Paddy + Wheat)\n")
cat("==============================================================================\n")

library(survey)
options(survey.lonely.psu = "adjust", survey.adjust.domain.lonely = TRUE)

make_strat_id <- function(df) {
  as.integer(factor(paste(df$state, df$stratum, df$substratumno, sep = "_")))
}

# Cell-level design degrees of freedom: PSUs minus strata in the domain.
cell_df <- function(d, ...) {
  if (!"strat_id" %in% names(d)) d$strat_id <- make_strat_id(d)
  g <- d %>% group_by(...)
  g %>% summarise(n_fsu = n_distinct(fsu_id), n_str = n_distinct(strat_id), .groups = "drop") %>%
    mutate(df_cell = pmax(n_fsu - n_str, 1L))
}

# ---------------------------------------------------------------------------
# Part 1: unit-value means and within-channel gaps
# ---------------------------------------------------------------------------
cat("\n[1] Unit-value means and gaps (full design, svyglm log-price) ...\n")

design_for <- function(d) {
  d <- d %>% mutate(strat_id = make_strat_id(.))
  svydesign(ids = ~fsu_id, strata = ~strat_id, weights = ~weight, data = d, nest = TRUE)
}

gap_rows <- list()
mean_rows <- list()

for (cr in c("Paddy/rice", "Wheat")) {
  d <- df_pw %>% filter(crop_unit == cr)
  d$caste_ch <- interaction(d$caste_cat, d$channel_grp3, sep = " | ", drop = TRUE)
  des <- design_for(d)

  # --- cell means, with PSU-based df ---
  m <- svyby(~unit_price, ~caste_ch, des, svymean, na.rm = TRUE, vartype = "se")
  mdf <- as.data.frame(m)
  names(mdf)[2] <- "mean_wtd"
  mdf <- mdf %>%
    separate(caste_ch, into = c("caste_cat", "channel_grp3"), sep = " \\| ") %>%
    left_join(cell_df(d, caste_cat, channel_grp3), by = c("caste_cat", "channel_grp3")) %>%
    mutate(
      tcrit = qt(0.975, df_cell),
      ci_l = mean_wtd - tcrit * se,
      ci_u = mean_wtd + tcrit * se,
      crop_unit = cr
    )

  # unweighted cell stats
  unw <- d %>% group_by(caste_cat, channel_grp3) %>%
    summarise(n_txn = n(), n_price = sum(!is.na(unit_price)),
              n_hh = n_distinct(hh_id), mean_unwtd = mean(unit_price, na.rm = TRUE),
              .groups = "drop")
  mdf <- mdf %>% left_join(unw, by = c("caste_cat", "channel_grp3"))
  mean_rows[[cr]] <- mdf

  # --- gaps from log-price interaction model ---
  mod <- svyglm(log(unit_price) ~ caste_cat * channel_grp3, design = des)
  co <- coef(mod)

  for (ch in CHANNEL_GRP3_LEVELS) {
    for (ca in setdiff(caste_levels, "General")) {
      v <- setNames(rep(0, length(co)), names(co))
      v[paste0("caste_cat", ca)] <- 1
      if (ch != CHANNEL_GRP3_LEVELS[1]) {
        nm <- paste0("caste_cat", ca, ":channel_grp3", ch)
        if (nm %in% names(v)) v[nm] <- 1
      }
      ct <- svycontrast(mod, v)
      est_log <- as.numeric(coef(ct))
      se_log  <- as.numeric(SE(ct))
      # cell df: the caste cell and its General comparator
      df_ca <- mdf$df_cell[mdf$caste_cat == ca & mdf$channel_grp3 == ch]
      df_ge <- mdf$df_cell[mdf$caste_cat == "General" & mdf$channel_grp3 == ch]
      df_g  <- max(1L, min(df_ca, df_ge))
      tcrit <- qt(0.975, df_g)
      gap_rows[[length(gap_rows) + 1]] <- tibble(
        crop_unit = cr, channel_grp3 = ch, caste_cat = ca,
        gap_pct = 100 * (exp(est_log) - 1),
        gap_ci_l = 100 * (exp(est_log - tcrit * se_log) - 1),
        gap_ci_u = 100 * (exp(est_log + tcrit * se_log) - 1),
        p_value = 2 * pt(-abs(est_log / se_log), df_g),
        df_gap = df_g,
        n_txn = mdf$n_txn[mdf$caste_cat == ca & mdf$channel_grp3 == ch],
        n_fsu = mdf$n_fsu[mdf$caste_cat == ca & mdf$channel_grp3 == ch]
      )
    }
  }
}

uv_out <- bind_rows(mean_rows) %>%
  select(crop_unit, channel_grp3, caste_cat, n_txn, n_price, n_hh, n_fsu, n_str,
         df_cell, mean_unwtd, mean_wtd, se, ci_l, ci_u)
write.csv(uv_out, file.path(RESULTS_DIR, "d6_unitvalue_ci.csv"), row.names = FALSE)
cat(sprintf("\n[OK] d6_unitvalue_ci.csv : %d rows\n", nrow(uv_out)))

gaps <- bind_rows(gap_rows) %>%
  mutate(p_holm = p.adjust(p_value, method = "holm")) %>%
  arrange(crop_unit, channel_grp3, caste_cat)
write.csv(gaps, file.path(RESULTS_DIR, "d6_gaps.csv"), row.names = FALSE)
cat(sprintf("[OK] d6_gaps.csv : %d rows\n", nrow(gaps)))

# ---------------------------------------------------------------------------
# Part 2: channel access by caste, BY VISIT (default)
# ---------------------------------------------------------------------------
cat("\n[2] Household channel access, by visit (domain = subset of full design) ...\n")

access_rows <- list()
for (cr in c("Paddy/rice", "Wheat")) {
  d <- df_pw %>% filter(crop_unit == cr) %>%
    mutate(use_Local = as.integer(channel_grp3 == "Local market"),
           use_Formal = as.integer(channel_grp3 == "Formal market"),
           use_Institutional = as.integer(channel_grp3 == "Institutional"))
  des <- design_for(d)

  for (v in sort(unique(d$visit))) {
    dv <- subset(des, visit == v)
    for (ch in CHANNEL_GRP3_LEVELS) {
      ind <- paste0("use_", sub(" market", "", ch))
      f <- as.formula(paste0("~", ind))
      m <- svyby(f, ~caste_cat, dv, svymean, na.rm = TRUE, vartype = "se")
      mdf <- as.data.frame(m); names(mdf)[2] <- "pct_wtd"; mdf$se <- mdf$se * 100
      mdf$pct_wtd <- mdf$pct_wtd * 100

      dd <- d %>% filter(visit == v)
      dfs <- cell_df(dd, caste_cat)
      mdf <- mdf %>% left_join(dfs, by = "caste_cat") %>%
        mutate(tcrit = qt(0.975, df_cell),
               ci_l = pct_wtd - tcrit * se,
               ci_u = pct_wtd + tcrit * se,
               crop_unit = cr, visit = as.character(v), channel_grp3 = ch,
               flag_n30 = n_fsu < 30)
      access_rows[[length(access_rows) + 1]] <- mdf
    }
  }
}
access_out <- bind_rows(access_rows) %>%
  select(crop_unit, visit, caste_cat, channel_grp3, n_fsu, n_str, df_cell,
         pct_wtd, se, ci_l, ci_u, flag_n30)
write.csv(access_out, file.path(RESULTS_DIR, "d6_access_ci.csv"), row.names = FALSE)
cat(sprintf("[OK] d6_access_ci.csv : %d rows\n", nrow(access_out)))

# ---------------------------------------------------------------------------
# Part 3: pooled access appendix (household-level design, hh_eff)
# ---------------------------------------------------------------------------
cat("\n[3] Pooled (visit-collapsed) access appendix ...\n")

pooled_rows <- list()
for (cr in c("Paddy/rice", "Wheat")) {
  hp <- df_pw %>% filter(crop_unit == cr) %>%
    group_by(hh_id) %>%
    summarise(
      caste_cat = dplyr::first(caste_cat),
      fsu_id = dplyr::first(fsu_id),
      state = dplyr::first(state), stratum = dplyr::first(stratum),
      substratumno = dplyr::first(substratumno),
      hh_w = dplyr::first(hh_eff),
      use_Local = as.integer(any(channel_grp3 == "Local market")),
      use_Formal = as.integer(any(channel_grp3 == "Formal market")),
      use_Institutional = as.integer(any(channel_grp3 == "Institutional")),
      .groups = "drop"
    ) %>%
    mutate(strat_id = make_strat_id(.))
  des <- svydesign(ids = ~fsu_id, strata = ~strat_id, weights = ~hh_w, data = hp, nest = TRUE)

  for (ch in CHANNEL_GRP3_LEVELS) {
    ind <- paste0("use_", sub(" market", "", ch))
    m <- svyby(as.formula(paste0("~", ind)), ~caste_cat, des, svymean,
               na.rm = TRUE, vartype = "se")
    mdf <- as.data.frame(m); names(mdf)[2] <- "pct_wtd"; mdf$se <- mdf$se * 100
    mdf$pct_wtd <- mdf$pct_wtd * 100
    dfs <- cell_df(hp, caste_cat)
    mdf <- mdf %>% left_join(dfs, by = "caste_cat") %>%
      mutate(tcrit = qt(0.975, df_cell),
             ci_l = pct_wtd - tcrit * se, ci_u = pct_wtd + tcrit * se,
             crop_unit = cr, visit = "Pooled", channel_grp3 = ch,
             flag_n30 = n_fsu < 30)
    pooled_rows[[length(pooled_rows) + 1]] <- mdf
  }
}
pooled_out <- bind_rows(pooled_rows) %>%
  select(crop_unit, visit, caste_cat, channel_grp3, n_fsu, n_str, df_cell,
         pct_wtd, se, ci_l, ci_u, flag_n30)
write.csv(pooled_out, file.path(RESULTS_DIR, "d6_access_pooled_ci.csv"), row.names = FALSE)
cat(sprintf("[OK] d6_access_pooled_ci.csv : %d rows\n", nrow(pooled_out)))

# ---------------------------------------------------------------------------
# Part 4: trimmed robustness for the gaps
# ---------------------------------------------------------------------------
cat("\n[4] Trimmed robustness (1%-99% + implausible flags excluded) ...\n")

trim_rows <- list()
for (cr in c("Paddy/rice", "Wheat")) {
  d <- df_pw %>% filter(crop_unit == cr, trim_sample == 1)
  des <- design_for(d)
  mod <- svyglm(log(unit_price) ~ caste_cat * channel_grp3, design = des)
  co <- coef(mod)
  dfs <- cell_df(d, caste_cat, channel_grp3)
  for (ch in CHANNEL_GRP3_LEVELS) {
    for (ca in setdiff(caste_levels, "General")) {
      v <- setNames(rep(0, length(co)), names(co))
      v[paste0("caste_cat", ca)] <- 1
      if (ch != CHANNEL_GRP3_LEVELS[1]) {
        nm <- paste0("caste_cat", ca, ":channel_grp3", ch)
        if (nm %in% names(v)) v[nm] <- 1
      }
      ct <- svycontrast(mod, v)
      est_log <- as.numeric(coef(ct)); se_log <- as.numeric(SE(ct))
      df_g <- max(1L, min(dfs$df_cell[dfs$caste_cat == ca & dfs$channel_grp3 == ch],
                          dfs$df_cell[dfs$caste_cat == "General" & dfs$channel_grp3 == ch]))
      tcrit <- qt(0.975, df_g)
      trim_rows[[length(trim_rows) + 1]] <- tibble(
        crop_unit = cr, channel_grp3 = ch, caste_cat = ca,
        gap_pct = 100 * (exp(est_log) - 1),
        gap_ci_l = 100 * (exp(est_log - tcrit * se_log) - 1),
        gap_ci_u = 100 * (exp(est_log + tcrit * se_log) - 1),
        p_value = 2 * pt(-abs(est_log / se_log), df_g), df_gap = df_g)
    }
  }
}
trim_out <- bind_rows(trim_rows) %>% mutate(p_holm = p.adjust(p_value, "holm"))
write.csv(trim_out, file.path(RESULTS_DIR, "d6_gaps_trim.csv"), row.names = FALSE)
cat(sprintf("[OK] d6_gaps_trim.csv : %d rows\n", nrow(trim_out)))

# ---------------------------------------------------------------------------
# Part 5: computed triage (no hard-coded verdicts)
# ---------------------------------------------------------------------------
cat("\n[5] Computing triage verdicts ...\n")

triage <- gaps %>%
  left_join(uv_out %>% select(crop_unit, channel_grp3, caste_cat,
                              mean_wtd, mean_ci_l = ci_l, mean_ci_u = ci_u, df_cell),
            by = c("crop_unit", "channel_grp3", "caste_cat")) %>%
  mutate(
    verdict = case_when(
      p_holm < 0.05 & gap_ci_u < 0 ~ "disadvantage (survives Holm)",
      p_holm < 0.05 & gap_ci_l > 0 ~ "advantage (survives Holm)",
      p_value < 0.05 ~ "suggestive (fails Holm)",
      TRUE ~ "not distinguishable from zero"
    ),
    fragile = (as.numeric(n_fsu) < 30) |
              (as.numeric(df_cell) < 30) |
              (as.numeric(df_gap) < 30)
  ) %>%
  select(crop_unit, channel_grp3, caste_cat, gap_pct, gap_ci_l, gap_ci_u,
         p_value, p_holm, df_gap, n_txn, n_fsu, df_cell, fragile, verdict)

write.csv(triage, file.path(RESULTS_DIR, "d6_triage.csv"), row.names = FALSE)

md <- c(
  "# T6 Triage: computed from design-based estimates",
  "",
  "Design: one svydesign per crop on the full crop sample; domains via subset();",
  "gaps from svyglm(log(unit_price) ~ caste * channel) with svycontrast;",
  "cell CIs use PSU-based df (FSUs minus strata in the cell); Holm adjustment",
  "across all crop x channel x caste gaps. No verdict is typed by hand.",
  "",
  "## Within-channel gaps vs General (%)",
  "",
  paste0("| Crop | Channel | Caste | Gap % | 95% CI | p (Holm) | n | FSU | df | Fragile | Verdict |"),
  paste0("|---|---|---|---:|---|---:|---:|---:|---:|---|---|"),
  apply(triage, 1, function(r) sprintf(
    "| %s | %s | %s | %.2f | [%.2f, %.2f] | %.4f | %s | %s | %s | %s | %s |",
    r["crop_unit"], r["channel_grp3"], r["caste_cat"],
    as.numeric(r["gap_pct"]), as.numeric(r["gap_ci_l"]), as.numeric(r["gap_ci_u"]),
    as.numeric(r["p_holm"]), r["n_txn"], r["n_fsu"], r["df_cell"],
    ifelse(r["fragile"] == "TRUE", "yes", "no"), r["verdict"])),
  "",
  "## Access by visit",
  "",
  "See d6_access_ci.csv. Within a crop x visit each household makes one major",
  "disposal, so channel shares within a caste sum to 100. The pooled panel",
  "(d6_access_pooled_ci.csv) is an appendix and is non-exclusive.",
  "",
  "## Trimmed robustness",
  "",
  "See d6_gaps_trim.csv. Headline gaps are untrimmed; this file repeats them on",
  "rows with trim_sample == 1."
)
writeLines(md, file.path(RESULTS_DIR, "d6_triage.md"))
cat("[OK] d6_triage.csv + d6_triage.md written.\n")

cat("\n==============================================================================\n")
cat(" D6 COMPLETE.\n")
cat("==============================================================================\n")
