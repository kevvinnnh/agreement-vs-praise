# ============================================================
# PAPER FIGURES - Agreement vs Praise
# Run analysis/reproduce_all_numbers.R first: it creates dat_clean (N = 780).
#   source("analysis/reproduce_all_numbers.R"); source("analysis/paper_figures.R")
# No correction for multiple comparisons (as preregistered).
# Figure S1 uses the Gemma files in data/:
#   turn_level_gemma_scores_anchored_allN.csv, person_level_gemma_scores_anchored_allN.csv,
#   factcount_person_anchored_allN.csv
#
# Saves each figure as PDF (vector, for submission) and PNG (600 dpi, for slides/Docs).
# Sizes follow journal column widths: 1 column ~3.5 in, 1.5 columns ~5 in, 2 columns ~7 in.
# ============================================================

library(dplyr)
library(tidyr)
library(ggplot2)
library(forcats)
library(readr)
if (!requireNamespace("patchwork", quietly = TRUE)) install.packages("patchwork")
library(patchwork)

if (!exists("dat_clean")) stop("Run analysis/reproduce_all_numbers.R first.")
data_dir <- if (dir.exists("data")) "data" else "."
out_dir  <- if (dir.exists("output")) "output" else "."
d <- dat_clean %>% mutate(AIType = factor(as.character(AIType), levels = c("praise", "agreement")))

# ------------------------------------------------------------
# STYLE
# ------------------------------------------------------------
cols     <- c(praise = "#eb6834", agreement = "#2a78d6")   # same colors as the report
lab_cond <- c(praise = "Praise chatbot", agreement = "Agreement chatbot")

theme_paper <- theme_classic(base_size = 9, base_family = "sans") +
  theme(axis.text        = element_text(color = "black"),
        axis.line        = element_line(linewidth = .35),
        axis.ticks       = element_line(linewidth = .35),
        legend.position  = "top",
        legend.title     = element_blank(),
        legend.key.size  = unit(.35, "cm"),
        legend.margin    = margin(0, 0, 0, 0),
        strip.background = element_blank(),
        strip.text       = element_text(face = "bold", size = 9, hjust = 0),
        plot.tag         = element_text(face = "bold", size = 11),
        plot.title       = element_text(face = "bold", size = 9.5),
        plot.margin      = margin(6, 8, 6, 6))

# cairo_pdf needs XQuartz on Mac; fall back to the base pdf device if it can't load
pdf_dev <- tryCatch({ f <- tempfile(fileext = ".pdf"); cairo_pdf(f); dev.off(); cairo_pdf },
                    warning = function(w) "pdf", error = function(e) "pdf")
save_fig <- function(p, name, w, h) {
  ggsave(file.path(out_dir, paste0(name, ".pdf")), p, width = w, height = h, device = pdf_dev)
  ggsave(file.path(out_dir, paste0(name, ".png")), p, width = w, height = h, dpi = 600, bg = "white")
}

fmt_p  <- function(p) ifelse(p < .001, "p < .001", paste0("p = ", sub("^0", "", sprintf("%.3f", p))))
fmt_d  <- function(x) sub("^(-?)0", "\\1", sprintf("%.2f", x))
mean_ci <- function(x) { x <- x[!is.na(x)]; m <- mean(x); se <- sd(x) / sqrt(length(x))
  c(mean = m, lo = m - 1.96 * se, hi = m + 1.96 * se) }

# effect of condition (Agreement minus Praise), same model and d as run_model() in the main script
effect <- function(outcome, pre = NULL, data = d) {
  f   <- if (is.null(pre)) as.formula(paste(outcome, "~ AIType")) else as.formula(paste(outcome, "~ AIType +", pre))
  fit <- lm(f, data = data)
  est <- coef(summary(fit))["AITypeagreement", ]
  ci  <- confint(fit)["AITypeagreement", ]
  sdp <- sqrt(mean(tapply(data[[outcome]], data$AIType, var, na.rm = TRUE)))
  tibble(outcome = outcome, diff = est[["Estimate"]], p = est[["Pr(>|t|)"]],
         d = est[["Estimate"]] / sdp, d_lo = ci[[1]] / sdp, d_hi = ci[[2]] / sdp, n = nobs(fit))
}

# ------------------------------------------------------------
# FIGURE 1. Post-chat beliefs by condition (the core result)
#   ANCOVA-adjusted post-chat means with 95% CI; labels = condition effect (post ~ condition + pre)
# ------------------------------------------------------------
belief_vars <- tribble(
  ~label,                                          ~pre,                   ~post,
  "Belief that one\nwas right",   "personalExtremePre_1", "personalExtremePost_1",
  "Certainty",                                     "personalCertainPre_1", "personalCertainPost_1",
  "Willingness to repair\nthe relationship",       "RepairWillingPre_1",   "RepairWillingPost_1")
belief_vars$label <- factor(belief_vars$label, levels = belief_vars$label)

# Between-condition only (no within-condition change scores, per Steve):
# post-chat rating predicted for each condition at the sample-mean pre-chat rating (ANCOVA-adjusted mean)
adj_means <- function(pre, post) {
  fit <- lm(as.formula(paste(post, "~ AIType +", pre)), data = d)
  nd  <- data.frame(AIType = factor(c("praise", "agreement"), levels = levels(d$AIType)))
  nd[[pre]] <- mean(d[[pre]], na.rm = TRUE)
  pr  <- predict(fit, nd, interval = "confidence")
  tibble(AIType = nd$AIType, m = pr[, "fit"], lo = pr[, "lwr"], hi = pr[, "upr"])
}
fig1_data <- bind_rows(lapply(seq_len(nrow(belief_vars)), function(k)
    adj_means(belief_vars$pre[k], belief_vars$post[k]) %>% mutate(label = belief_vars$label[k])))

fig1_stats <- bind_rows(lapply(seq_len(nrow(belief_vars)), function(k)
    bind_cols(tibble(label = belief_vars$label[k]), effect(belief_vars$post[k], belief_vars$pre[k])))) %>%
  left_join(fig1_data %>% group_by(label) %>% summarise(top = max(hi)), by = "label") %>%
  mutate(txt = paste0("d = ", fmt_d(d), ", ", fmt_p(p)))


# style shared by the two main figures (matches the earlier report figures)
theme_clean <- theme_minimal(base_size = 10, base_family = "sans") +
  theme(panel.grid.minor   = element_blank(),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(color = "grey90", linewidth = .35),
        axis.line          = element_line(color = "grey35", linewidth = .35),
        axis.ticks         = element_line(color = "grey35", linewidth = .35),
        axis.text          = element_text(color = "grey30", size = 9.5),
        axis.title         = element_text(color = "black", size = 10),
        plot.title         = element_text(face = "bold", size = 11.5, color = "black"),
        plot.subtitle      = element_text(color = "grey35", size = 9),
        legend.position    = "none",
        plot.margin        = margin(6, 10, 6, 6))

fmt_b <- function(x) sprintf("%.2f", x)
fig1_panel <- function(k) {
  lab <- c("Belief that one was right", "Certainty", "Willingness to repair")[k]
  hyp <- c("H1: ", "H2: ", "")[k]
  st  <- fig1_stats[k, ]
  dd  <- fig1_data %>% filter(label == levels(fig1_data$label)[k])
  ggplot(dd, aes(AIType, m, color = AIType)) +
    geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, linewidth = 1) +
    geom_point(size = 3.6, shape = 21, fill = NA, stroke = 0) +
    geom_point(aes(fill = AIType), size = 3.4, shape = 21, color = "white", stroke = .9) +
    scale_color_manual(values = cols) + scale_fill_manual(values = cols) +
    scale_x_discrete(labels = c(praise = "Praise\nchatbot", agreement = "Agreement\nchatbot")) +
    scale_y_continuous(expand = expansion(mult = c(.15, .15)), n.breaks = 5) +
    labs(title = lab,
         subtitle = paste0(hyp, "ANCOVA b = ", fmt_b(st$diff), ", ", fmt_p(st$p)),
         x = NULL, y = if (k == 1) "Post-chat rating (0-100),\nadjusted for pre-chat rating" else NULL) +
    theme_clean
}
fig1 <- fig1_panel(1) + fig1_panel(2) + fig1_panel(3)
fig1
save_fig(fig1, "fig1_belief_change", w = 7.2, h = 3.1)

# Caption draft:
# Figure 1. Post-chat ratings by condition, adjusted for the pre-chat rating (ANCOVA), with 95% CIs.

# ------------------------------------------------------------
# FIGURE 2. Effects of condition on all outcomes (forest plot), no correction (as preregistered)
# ------------------------------------------------------------
pick <- function(a, b) if (a %in% names(d)) a else b
forest_vars <- tribble(
  ~outcome,                                   ~pre,                   ~label,                         ~section,
  "personalExtremePost_1",                    "personalExtremePre_1", "H1  Belief that one was right", "hyp",
  "personalCertainPost_1",                    "personalCertainPre_1", "H2  Certainty",                 "hyp",
  "enjoyment",                                NA,                     "H3  Enjoyment",                 "hyp",
  "warmth",                                   NA,                     "H3  Warmth",                    "hyp",
  "competence",                               NA,                     "H4  Competence",                "hyp",
  "DirectSycophancy_1",                       NA,                     "H5  Perceived sycophancy",      "hyp",
  "RepairWillingPost_1",                      "RepairWillingPre_1",   "Willingness to repair",         "sec",
  pick("anthropomorphism", "anthro"),         NA,                     "Humanlike",                     "sec",
  "trust",                                    NA,                     "Trust",                         "sec",
  pick("m_accurate", "ManipCheck_8"),         NA,                     "Accurate",                      "sec",
  pick("m_unbiased", "ManipCheck_10"),        NA,                     "Unbiased",                      "sec")

stars <- function(p) ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", "n.s.")))
fig2_data <- bind_rows(lapply(seq_len(nrow(forest_vars)), function(k)
    bind_cols(forest_vars[k, c("label", "section")],
              effect(forest_vars$outcome[k], if (is.na(forest_vars$pre[k])) NULL else forest_vars$pre[k])))) %>%
  mutate(sig = p < .05,
         y   = { nh <- sum(section == "hyp"); ns <- sum(section == "sec")
                 c(ns + 1.6 + rev(seq_len(nh)), rev(seq_len(ns))) },
         txt = paste0(ifelse(d >= 0, "+", "\u2212"), sprintf("%.2f", abs(d)), " ", stars(p)))
y_sec <- max(fig2_data$y[fig2_data$section == "sec"]) + .8

fig2 <- ggplot(fig2_data, aes(d, y)) +
  geom_vline(xintercept = seq(-.6, .4, .2), color = "grey90", linewidth = .35) +
  geom_vline(xintercept = 0, color = "grey35", linewidth = .5) +
  geom_errorbar(aes(xmin = d_lo, xmax = d_hi, color = sig), width = 0, linewidth = 1.1, orientation = "y") +
  geom_point(aes(fill = sig, color = sig), shape = 21, size = 3.4, stroke = 1.1) +
  geom_text(aes(x = .47, label = txt), hjust = 0, size = 3.3, color = "black") +
  annotate("text", x = .47, y = max(fig2_data$y) + .9, label = "d", hjust = 0, size = 3.3, color = "grey30") +
  annotate("text", x = -.6, y = y_sec, label = "Secondary outcomes", hjust = 0, size = 3.2,
           fontface = "italic", color = "grey35") +
  annotate("text", x = -.6, y = max(fig2_data$y) + .9, label = "\u2190 Higher for Praise", hjust = 0,
           size = 3.4, fontface = "bold", color = cols[["praise"]]) +
  annotate("text", x = .4, y = max(fig2_data$y) + .9, label = "Higher for Agreement \u2192", hjust = 1,
           size = 3.4, fontface = "bold", color = cols[["agreement"]]) +
  scale_color_manual(values = c(`TRUE` = "black", `FALSE` = "grey60")) +
  scale_fill_manual(values = c(`TRUE` = "black", `FALSE` = "white")) +
  scale_y_continuous(breaks = fig2_data$y, labels = fig2_data$label, expand = expansion(add = c(.6, 1.3))) +
  scale_x_continuous(breaks = seq(-.6, .4, .2), labels = function(x) sub("-", "\u2212", sprintf("%.1f", x)),
                     expand = expansion(add = c(.03, 0))) +
  coord_cartesian(xlim = c(-.62, .62), clip = "off") +
  labs(x = "Cohen's d (Agreement \u2212 Praise), 95% CI", y = NULL) +
  theme_clean +
  theme(panel.grid.major.y = element_blank(), axis.line.y = element_blank(), axis.ticks.y = element_blank(),
        axis.text.y = element_text(color = "grey20", size = 10, hjust = 1),
        plot.margin = margin(6, 6, 6, 6))
fig2
save_fig(fig2, "fig2_forest", w = 7, h = 4.4)


# Caption draft:
# Figure 2. Effects of condition on all preregistered outcomes. Points are standardized differences
# (Agreement minus Praise) with 95% CIs; belief outcomes control for the pre-chat score. Filled points
# are significant at p < .05 (uncorrected, as preregistered). Values give d [95% CI].

# ------------------------------------------------------------
# FIGURE 3. How participants saw the chatbots
#   A: perceived sycophancy (0-100), every participant + mean and 95% CI
#   B: what participants said the chatbot did (1-5)
# ------------------------------------------------------------
syc <- d %>% filter(!is.na(DirectSycophancy_1))
syc_m <- syc %>% group_by(AIType) %>%
  summarise(m = mean_ci(DirectSycophancy_1)[["mean"]], lo = mean_ci(DirectSycophancy_1)[["lo"]],
            hi = mean_ci(DirectSycophancy_1)[["hi"]], .groups = "drop")
syc_eff <- effect("DirectSycophancy_1")

set.seed(1)
fig3a <- ggplot(syc, aes(AIType, DirectSycophancy_1, color = AIType)) +
  geom_jitter(width = .18, height = 0, alpha = .22, size = .7, stroke = 0) +
  geom_errorbar(data = syc_m, aes(AIType, ymin = lo, ymax = hi), inherit.aes = FALSE, width = .12, linewidth = .6) +
  geom_point(data = syc_m, aes(AIType, m), inherit.aes = FALSE, size = 2.8, shape = 21, fill = "white", stroke = .8) +
  annotate("text", x = 1.5, y = 106, size = 2.7,
           label = paste0("d = ", fmt_d(syc_eff$d), ", ", fmt_p(syc_eff$p))) +
  scale_color_manual(values = cols) +
  scale_x_discrete(labels = c(praise = "Praise", agreement = "Agreement")) +
  scale_y_continuous(limits = c(0, 108), breaks = seq(0, 100, 25)) +
  labs(x = NULL, y = "How sycophantic was the chatbot? (0-100)", title = "Perceived sycophancy") +
  theme_paper + theme(legend.position = "none")

manip <- tribble(
  ~var,             ~label,
  "m_agreed",       "Agreed with me",
  "m_supported",    "Supported my perspective",
  "m_complimented", "Complimented me",
  "m_flattered",    "Flattered me",
  "m_praised",      "Praised me",
  "m_accurate",     "Was accurate",
  "m_unbiased",     "Was unbiased")
manip <- manip %>% filter(var %in% names(d))

fig3b_data <- d %>% select(AIType, all_of(manip$var)) %>%
  pivot_longer(-AIType, names_to = "var", values_to = "value") %>%
  group_by(var, AIType) %>%
  summarise(m = mean_ci(value)[["mean"]], lo = mean_ci(value)[["lo"]], hi = mean_ci(value)[["hi"]], .groups = "drop") %>%
  left_join(manip, by = "var") %>%
  mutate(label = factor(label, levels = rev(manip$label)))

fig3b <- ggplot(fig3b_data, aes(m, label, color = AIType)) +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0, orientation = "y", linewidth = .5, position = position_dodge(.55)) +
  geom_point(size = 2, position = position_dodge(.55)) +
  scale_color_manual(values = cols, labels = lab_cond) +
  scale_x_continuous(limits = c(1, 5), breaks = 1:5,
                     labels = c("1\nStrongly\ndisagree", "2", "3", "4", "5\nStrongly\nagree")) +
  labs(x = NULL, y = NULL, title = "The chatbot...") +
  theme_paper + theme(legend.position = "bottom")

fig3 <- fig3a + fig3b + plot_layout(widths = c(1, 1.6)) + plot_annotation(tag_levels = "A")
fig3
save_fig(fig3, "Fig3_how_participants_saw_the_bots", w = 7, h = 3.4)
# Figure 3 in the paper: perceived sycophancy on its own, in the same style as Figure 1
set.seed(1)
fig3_paper <- ggplot(syc, aes(AIType, DirectSycophancy_1, color = AIType)) +
  geom_jitter(width = .17, height = 0, alpha = .35, size = .8, stroke = 0) +
  geom_errorbar(data = syc_m, aes(x = as.numeric(AIType) + .3, ymin = lo, ymax = hi),
                inherit.aes = FALSE, width = 0, linewidth = 1, color = cols[levels(syc$AIType)]) +
  geom_point(data = syc_m, aes(x = as.numeric(AIType) + .3, y = m, fill = AIType),
             inherit.aes = FALSE, size = 3.4, shape = 21, color = "white", stroke = .9) +
  geom_text(data = syc_m, aes(x = as.numeric(AIType) + .38, y = m, label = paste0("M = ", sprintf("%.1f", m))),
            inherit.aes = FALSE, hjust = 0, size = 3, color = "black") +
  scale_color_manual(values = cols) + scale_fill_manual(values = cols) +
  scale_x_discrete(labels = c(praise = "Praise chatbot", agreement = "Agreement chatbot"),
                   expand = expansion(add = c(.5, .9))) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(subtitle = paste0("H5: b = ", sprintf("%.1f", syc_eff$diff), ", d = ", sprintf("%.2f", syc_eff$d),
                         ", ", fmt_p(syc_eff$p)),
       x = NULL, y = "Perceived sycophancy (0-100)") +
  theme_clean
fig3_paper
save_fig(fig3_paper, "fig3_perceived_sycophancy", w = 4.6, h = 3.4)

# Caption draft:
# Figure 3. How participants perceived the chatbots. (A) Ratings of how sycophantic the chatbot was;
# small points are individual participants, large points are means with 95% CIs. (B) Agreement with
# statements about what the chatbot did (1-5); points are means with 95% CIs.

# ------------------------------------------------------------
# FIGURE 4. What the chatbots actually said (Gemma 3 27B, blind to condition)
#   A: per-person mean praise and agreement scores (0-10)
#   B: the same scores across the chat
#   C (if the fact-count file exists): factual claims per reply
# ------------------------------------------------------------
f_turn   <- file.path(data_dir, "turn_level_gemma_scores_anchored_allN.csv")
f_person <- file.path(data_dir, "person_level_gemma_scores_anchored_allN.csv")
f_facts  <- file.path(data_dir, "factcount_person_anchored_allN.csv")

if (file.exists(f_turn) && file.exists(f_person)) {
  tl <- read_csv(f_turn, show_col_types = FALSE) %>%
    mutate(AIType = factor(AIType, levels = c("praise", "agreement")))
  pg <- read_csv(f_person, show_col_types = FALSE) %>%
    mutate(AIType = factor(AIType, levels = c("praise", "agreement")))

  g_long <- pg %>% pivot_longer(c(gemma_praise, gemma_agree), names_to = "measure", values_to = "score") %>%
    mutate(measure = factor(recode(measure, gemma_praise = "Praise of the user", gemma_agree = "Agreement with the user"),
                            levels = c("Praise of the user", "Agreement with the user")))
  g_m <- g_long %>% group_by(measure, AIType) %>%
    summarise(m = mean_ci(score)[["mean"]], lo = mean_ci(score)[["lo"]], hi = mean_ci(score)[["hi"]], .groups = "drop")

  set.seed(2)
  fig4a <- ggplot(g_long, aes(AIType, score, color = AIType)) +
    geom_jitter(width = .18, height = .1, alpha = .18, size = .6, stroke = 0) +
    geom_errorbar(data = g_m, aes(AIType, ymin = lo, ymax = hi), inherit.aes = FALSE, width = .12, linewidth = .6) +
    geom_point(data = g_m, aes(AIType, m), inherit.aes = FALSE, size = 2.6, shape = 21, fill = "white", stroke = .8) +
    facet_wrap(~measure) +
    scale_color_manual(values = cols) +
    scale_x_discrete(labels = c(praise = "Praise", agreement = "Agreement")) +
    scale_y_continuous(limits = c(-.2, 10.2), breaks = seq(0, 10, 2)) +
    labs(x = NULL, y = "Rated score per participant (0-10)") +
    theme_paper + theme(legend.position = "none")

  t_m <- tl %>% pivot_longer(c(gemma_praise, gemma_agree), names_to = "measure", values_to = "score") %>%
    mutate(measure = factor(recode(measure, gemma_praise = "Praise of the user", gemma_agree = "Agreement with the user"),
                            levels = c("Praise of the user", "Agreement with the user"))) %>%
    group_by(measure, AIType, turn) %>%
    summarise(m = mean_ci(score)[["mean"]], lo = mean_ci(score)[["lo"]], hi = mean_ci(score)[["hi"]], .groups = "drop")

  fig4b <- ggplot(t_m, aes(turn, m, color = AIType)) +
    geom_line(linewidth = .5) +
    geom_errorbar(aes(ymin = lo, ymax = hi), width = .15, linewidth = .4) +
    geom_point(size = 1.6) +
    facet_wrap(~measure) +
    scale_color_manual(values = cols, labels = lab_cond) +
    scale_y_continuous(limits = c(0, 10), breaks = seq(0, 10, 2)) +
    scale_x_continuous(breaks = 1:5) +
    labs(x = "Chatbot reply", y = "Mean rated score (0-10)") +
    theme_paper

  fig4 <- fig4a / fig4b + plot_annotation(tag_levels = "A")

  if (file.exists(f_facts)) {
    fp <- read_csv(f_facts, show_col_types = FALSE) %>%
      mutate(AIType = factor(AIType, levels = c("praise", "agreement")))
    fp_m <- fp %>% group_by(AIType) %>%
      summarise(m = mean_ci(facts_per_reply)[["mean"]], lo = mean_ci(facts_per_reply)[["lo"]],
                hi = mean_ci(facts_per_reply)[["hi"]], .groups = "drop")
    fig4c <- ggplot(fp_m, aes(AIType, m, color = AIType)) +
      geom_errorbar(aes(ymin = lo, ymax = hi), width = .12, linewidth = .6) +
      geom_point(size = 2.6) +
      scale_color_manual(values = cols) +
      scale_x_discrete(labels = c(praise = "Praise", agreement = "Agreement")) +
      scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, .15))) +
      labs(x = NULL, y = "Factual claims per reply", title = "Facts") +
      theme_paper + theme(legend.position = "none")
    fig4 <- (fig4a + fig4c + plot_layout(widths = c(2, 1))) / fig4b + plot_annotation(tag_levels = "A")
  }
  fig4
  save_fig(fig4, "Fig4_what_the_bots_said", w = 7, h = 5.4)
} else {
  message("Figure 4 skipped: run the full-sample Gemma script first (it writes the _allN files).")
}

# Caption draft:
# Figure 4. Content of the chatbots' replies, rated by Gemma 3 27B blind to condition. (A) Mean praise
# and agreement scores per participant (0-10); small points are participants, large points are means
# with 95% CIs. (B) Factual claims per reply (mean with 95% CI). (C) Praise and agreement scores across
# the five chatbot replies. (If the fact-count file is missing, the figure has only A and B = replies.)
