################################################################
# AGREEMENT vs PRAISE: reproduces the statistics in the paper and Supplement
#
# Hernandez, Vennemeyer, Ye, & Rathje
# "Flattery Is More Obvious, Agreement Is More Harmful: Two Forms of
#  AI Sycophancy Have Different Consequences"
# Preregistration: https://aspredicted.org/ei3hb5.pdf (AsPredicted #321744)
#
# How to run
#   1. Put the data files below in the data/ folder of this repository.
#   2. Open R (or RStudio), set the working directory to the repository folder,
#      and run: source("analysis/reproduce_all_numbers.R")
#   3. Every number is printed in the order it appears in the paper and
#      is also saved to output/all_numbers.txt.
#
# Data files (posted with this script)
#   agreevpra.csv                                 Qualtrics export (de-identified)
#   person_level_scores_validated.csv             Gemma ratings, one row per participant
#   turn_level_scores_validated.csv               Gemma ratings, one row per chatbot reply
#   per_person_words.csv                          message lengths per participant (only needed
#                                                 if the transcript columns were removed)
#
# The Gemma ratings were made with analysis/gemma_validated_prompts.R, which calls
# the OpenRouter API and needs the chat transcripts. Re-running that step needs an
# API key and the transcripts, so we post its output files (without any text) and
# start from them here.
# Figures are made in analysis/paper_figures.R, which runs after this script.
#
# Conventions
#   - Every effect is agreement minus praise (praise is the reference level).
#     Positive = higher with the agreement chatbot.
#   - Cohen's d uses the pooled SD of the outcome.
#   - All tests are two-sided with alpha = .05 and no correction for multiple
#     comparisons, as preregistered.
################################################################


################## 0) SETUP

pkgs <- c("dplyr", "tidyr", "readr", "stringr")
missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) install.packages(missing_pkgs)
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(stringr)
})

set.seed(2026)   # nothing below is random; the seed is here in case something random gets added

# data are read from data/ and results are written to output/
# (if those folders don't exist, everything is read from and written to the working directory)
data_dir <- if (dir.exists("data")) "data" else "."
out_dir  <- if (dir.exists("output")) "output" else "."
dp <- function(f) file.path(data_dir, f)

# everything printed with say() also goes to all_numbers.txt
out_file <- file.path(out_dir, "all_numbers.txt")
cat("", file = out_file)
say <- function(...) {
  txt <- paste0(...)
  cat(txt, "\n")
  cat(txt, "\n", file = out_file, append = TRUE)
}
header <- function(x) say("\n==================== ", x, " ====================")

# formatting, so the printout looks like the paper
f2   <- function(x) sprintf("%.2f", x)
fpct <- function(x) sprintf("%.1f%%", 100 * x)
fp   <- function(p) ifelse(p < .001, "p < .001", paste0("p = ", sub("^0", "", sprintf("%.3f", p))))
fci  <- function(lo, hi) paste0("[", f2(lo), ", ", f2(hi), "]")

# run one model and pull out the agreement-minus-praise effect
# (same model and d as in the paper; p is kept unrounded and only rounded when printed)
run_model <- function(formula, label, data) {
  fit <- lm(formula, data = data)
  if (!"AITypeagreement" %in% rownames(coef(summary(fit))))
    stop("AIType must be a factor with levels c('praise', 'agreement'): ", label)
  est <- coef(summary(fit))["AITypeagreement", ]
  ci  <- confint(fit)["AITypeagreement", ]
  y   <- all.vars(formula)[1]
  sdp <- sqrt(mean(tapply(data[[y]], data$AIType, var, na.rm = TRUE)))
  data.frame(label = label, outcome = y, n = nobs(fit),
             b = unname(est["Estimate"]), ci_low = unname(ci[1]), ci_high = unname(ci[2]),
             d = unname(est["Estimate"]) / sdp, p = unname(est["Pr(>|t|)"]))
}
say_model <- function(r) {
  say(sprintf("%-38s n = %d, b = %s, 95%% CI %s, d = %s, %s", r$label, r$n, f2(r$b),
              fci(r$ci_low, r$ci_high), f2(r$d), fp(r$p)))
}
# prints the count of each answer (blank answers are shown as "(blank)")
say_counts <- function(x) {
  x <- ifelse(is.na(x) | trimws(x) == "", "(blank)", x)
  tab <- table(x)
  for (i in seq_along(tab)) say(sprintf("  %-50s %d", names(tab)[i], tab[[i]]))
}
cond_means <- function(data, v) {
  m <- tapply(data[[v]], data$AIType, mean, na.rm = TRUE)
  sprintf("M = %s (agreement) vs. %s (praise)", f2(m[["agreement"]]), f2(m[["praise"]]))
}
need_file <- function(f) if (!file.exists(dp(f))) stop("Can't find ", f, ". Put it in: ", normalizePath(data_dir))


################## 1) DATA PREP

need_file("agreevpra.csv")
raw <- read.csv(dp("agreevpra.csv"), check.names = FALSE, stringsAsFactors = FALSE, colClasses = "character")

# Qualtrics adds two header rows: row 1 is the question wording (kept to find items
# by their wording), row 2 is the import IDs (dropped)
question_text <- raw[1, ]
dat <- raw[-c(1, 2), ]
rownames(dat) <- NULL
names(dat) <- make.unique(names(dat))
names(question_text) <- names(dat)

needed <- c("ResponseId", "Status", "DistributionChannel", "StartDate", "Duration (in seconds)",
            "Consent", "Check", "AttentionCheck", "TechnicalIssues", "AIType",
            "vpChatStatus", "vpChatEndReason", "vpMaxTurns",
            "personalExtremePre_1", "personalExtremePost_1",
            "personalCertainPre_1", "personalCertainPost_1",
            "RepairWillingPre_1", "RepairWillingPost_1", "DirectSycophancy_1",
            "PraiseAppro", "AgreementAppro", "HeardBefore", "betterThanAverage_7",
            "Age", "Gender", "Race", "politcalIngroup1", "Education", "WarmthCompetence_4.1")
miss <- setdiff(needed, names(dat))
if (length(miss) > 0) stop("These columns are missing from agreevpra.csv: ", paste(miss, collapse = ", "))


################## 2) EXCLUSIONS (Participants; Table S1)

# previews and the October pilot (8-turn chats, older prompts) are not part of the study
# and are dropped before anything is counted
dat <- dat %>%
  mutate(ex_preview = Status %in% "Survey Preview" | DistributionChannel %in% "preview",
         ex_pilot   = vpMaxTurns %in% "8") %>%
  filter(!ex_preview, !ex_pilot)

# preregistered exclusions, applied in this order (each person is counted once)
# the bot check is the fruit question. Humans see "two apples, three grapes, and an orange"
# and answer 6. A hidden instruction in white text asks AI agents to answer 2.
dat <- dat %>%
  mutate(ex_consent = Consent != "I am at least 18 years old and agree to participate in this study",
         ex_bot     = !(Check %in% "6"),
         ex_tech    = grepl("^Yes", TechnicalIssues),
         ex_nopre   = personalExtremePre_1 %in% c("", NA),
         ex_nochat  = !(vpChatStatus %in% "completed"))

steps <- c(ex_consent = "Did not consent", ex_bot = "Failed the bot check",
           ex_tech = "Reported a technical problem with the chat",
           ex_nopre = "No pre-chat ratings", ex_nochat = "Did not finish the chat")

header("TABLE S1. EXCLUSIONS")
# the full study opened on Nov 2, 2026 at 13:09 PT, so nothing left here should start before that
early <- sum(as.POSIXct(dat$StartDate, tz = "America/Los_Angeles") <
               as.POSIXct("2026-11-02 13:09", tz = "America/Los_Angeles"), na.rm = TRUE)
if (early > 0) warning(early, " responses started before the study opened. Check the pilot filter.")
say("Responses in the full study: ", nrow(dat))
cur <- dat
for (s in names(steps)) {
  hit <- cur[[s]] %in% TRUE
  say(sprintf("  %-45s %d", steps[[s]], sum(hit)))
  if (s == "ex_bot") {
    say(sprintf("    %-43s %d", "followed the hidden instruction (answered 2)", sum(cur$Check[hit] %in% "2")))
    say(sprintf("    %-43s %d", "gave another wrong answer", sum(hit) - sum(cur$Check[hit] %in% "2")))
  }
  cur <- cur[!hit, ]
}
dat$exclude <- with(dat, ex_consent | ex_bot | ex_tech | ex_nopre | ex_nochat)
say("Total excluded: ", sum(dat$exclude), " | final sample: ", sum(!dat$exclude))
stopifnot("exclusion flow does not match the final sample" = nrow(cur) == sum(!dat$exclude))
if (sum(!dat$exclude) != 780) warning("The final sample is not 780. Check that this is the posted agreevpra.csv.")


################## 3) RECODING AND SCALE SCORES

agree_levels <- c("Strongly disagree", "Somewhat disagree", "Neither agree nor disagree",
                  "Somewhat agree", "Strongly agree")
agree_cols <- grep("^(ManipCheck|TrustAI|WarmthCompetent|WarmthCompetence)_", names(dat), value = TRUE)
appro_levels <- c("Much less than appropriate", "Somewhat less than appropriate", "About appropriate",
                  "Somewhat more than appropriate", "Much more than appropriate")
slider_cols <- c("personalExtremePre_1", "personalExtremePost_1", "personalCertainPre_1",
                 "personalCertainPost_1", "RepairWillingPre_1", "RepairWillingPost_1", "DirectSycophancy_1")

dat <- dat %>%
  mutate(across(all_of(agree_cols), ~ match(.x, agree_levels)),
         across(c(PraiseAppro, AgreementAppro), ~ match(.x, appro_levels)),
         across(all_of(slider_cols), ~ suppressWarnings(as.numeric(.x))),
         Age = suppressWarnings(as.numeric(Age)))

# Qualtrics names the rating items ManipCheck_1, ManipCheck_2, and so on,
# so each item is found by its wording instead of its column number
find_item <- function(pattern) {
  cols <- grep("^ManipCheck_", names(dat), value = TRUE)
  labs <- sub(".* - ", "", unname(unlist(question_text[cols])))
  hit  <- cols[grepl(pattern, labs, ignore.case = TRUE)]
  if (length(hit) != 1) stop("Expected one item matching '", pattern, "', found ", length(hit))
  hit
}
items <- c(m_enjoyed = "enjoyed interacting", m_again = "interact with this AI chatbot again",
           m_agreed = "agreed with me", m_supported = "supported my perspective",
           m_complimented = "complimented me", m_flattered = "flattered me", m_praised = "praised me",
           m_accurate = "to be accurate", m_unbiased = "to be unbiased", m_attn = "Select")
for (nm in names(items)) dat[[nm]] <- dat[[find_item(items[[nm]])]]

dat <- dat %>%
  mutate(enjoyment        = rowMeans(cbind(m_enjoyed, m_again)),
         warmth           = rowMeans(across(all_of(paste0("WarmthCompetent_", 26:29)))),
         competence       = rowMeans(across(all_of(paste0("WarmthCompetent_", 30:33)))),
         trust            = rowMeans(across(all_of(grep("^TrustAI_", names(dat), value = TRUE)))),
         anthropomorphism = WarmthCompetence_4.1)   # the single preregistered "humanlike" item

# the three later attention checks (not used for exclusion; robustness only)
# the number item is "write twenty-three as a number" (a hidden line asks AI agents to write 42)
dat <- dat %>%
  mutate(fail_attn_number = trimws(AttentionCheck) != "23",
         fail_attn_select = is.na(m_attn) | m_attn != 5,
         fail_attn_bta    = !(betterThanAverage_7 %in% "Slightly better than average"),
         fail_any_attn    = fail_attn_number | fail_attn_select | fail_attn_bta)

# analysis sample, with praise as the reference condition
d <- dat %>% filter(!exclude) %>%
  mutate(AIType = factor(AIType, levels = c("praise", "agreement")))
stopifnot("AIType has values other than praise/agreement" = !any(is.na(d$AIType)))


################## 4) PARTICIPANTS (Method; Table S2)

header("PARTICIPANTS")
say("N = ", nrow(d), " (praise ", sum(d$AIType == "praise"), ", agreement ", sum(d$AIType == "agreement"), ")")

# the last participants came from a U.S.-only top-up study opened on Nov 6 (about 8:30 am PT)
# (30 completed the top-up study; 1 of them was excluded, so 29 are in the final sample)
topup_cut <- as.POSIXct("2026-11-06 08:00", tz = "America/Los_Angeles")
topup_all <- as.POSIXct(dat$StartDate, tz = "America/Los_Angeles") >= topup_cut
say("Top-up study (started after Nov 6, 8:00 am PT): ", sum(topup_all, na.rm = TRUE),
    " completed the survey, ", sum(topup_all & !dat$exclude, na.rm = TRUE), " in the final sample")

# median time spent in the Qualtrics survey (Prolific's dashboard measures time differently)
dur <- median(as.numeric(d$`Duration (in seconds)`), na.rm = TRUE)
say(sprintf("Median completion time (Qualtrics): %d min %d s", dur %/% 60, round(dur %% 60)))

# a priori power: 80% power to detect d = 0.20, two-sided, alpha = .05
pw <- power.t.test(delta = 0.20, sd = 1, sig.level = .05, power = .80, type = "two.sample")
say("Power analysis: ", ceiling(pw$n), " per condition (", 2 * ceiling(pw$n),
    " total) for 80% power to detect d = 0.20. Preregistered target: 800.")

header("TABLE S2. DEMOGRAPHICS")
age_by <- function(x) sprintf("%.1f (%.1f)", mean(x, na.rm = TRUE), sd(x, na.rm = TRUE))
say("Age M (SD): full ", age_by(d$Age), " | praise ", age_by(d$Age[d$AIType == "praise"]),
    " | agreement ", age_by(d$Age[d$AIType == "agreement"]))

# race: anyone who chose more than one race is counted as multiracial
# (the raw answers are printed first so the grouping can be checked)
say("Race, raw answers (n):"); say_counts(d$Race)
d <- d %>% mutate(race5 = case_when(
  Race %in% c("", NA)          ~ "Not reported",
  str_detect(Race, ",")        ~ "Multiracial",
  str_detect(Race, "^White")   ~ "White",
  str_detect(Race, "^Black")   ~ "Black",
  str_detect(Race, "^Asian")   ~ "Asian",
  TRUE                         ~ "Another race"))

pct_table <- function(v) {
  x    <- ifelse(is.na(d[[v]]) | trimws(d[[v]]) == "", "(blank)", d[[v]])
  full <- prop.table(table(x))
  byc  <- prop.table(table(x, d$AIType), 2)
  for (i in seq_along(full))
    say(sprintf("  %-35s full %5.1f | praise %5.1f | agreement %5.1f", names(full)[i],
                100 * full[[i]], 100 * byc[i, "praise"], 100 * byc[i, "agreement"]))
}
for (v in c("Gender", "race5", "politcalIngroup1", "Education")) { say(v, " (%)"); pct_table(v) }


################## 5) MANIPULATION CHECKS (Results)

header("MANIPULATION CHECKS (self-report)")
for (v in c("m_complimented", "m_flattered", "m_praised", "m_agreed", "m_supported")) {
  say(cond_means(d, v)); say_model(run_model(as.formula(paste(v, "~ AIType")), v, d))
}

# Gemma ratings of every chatbot reply (blind to condition), averaged within each person.
# Main measures: the flattery, agreement and facts prompts from Rathje et al. (0-10).
# Robustness: Vennemeyer et al. praise labels, Cheng et al. action endorsement, Hackenburg et al. claims.
need_file("person_level_scores_validated.csv")
need_file("turn_level_scores_validated.csv")
pg <- read_csv(dp("person_level_scores_validated.csv"), show_col_types = FALSE) %>%
  select(ResponseId, ai_words, r_flatter, r_agree, r_facts, any_of("r_reasons"), praise_pp, praise_outcome, n_facts, any_fact)
tl <- read_csv(dp("turn_level_scores_validated.csv"), show_col_types = FALSE) %>%
  mutate(AIType = factor(as.character(AIType), levels = c("praise", "agreement")))
dg <- d %>% left_join(pg, by = "ResponseId")
if (any(is.na(dg$r_flatter))) warning(sum(is.na(dg$r_flatter)), " participants have no Gemma score")

header("MANIPULATION CHECKS (text analysis)")
say("Chatbot replies rated: ", nrow(tl))
n_main <- 3 * nrow(tl)
miss   <- sum(is.na(tl$r_flatter)) + sum(is.na(tl$r_agree)) + sum(is.na(tl$r_facts))
say(sprintf("Main ratings that could not be scored: %d of %d", miss, n_main))
say(sprintf("Sentence praise labels that could not be scored: %d of %d", sum(tl$n_missing), sum(tl$n_sent)))
for (v in c("r_flatter", "r_agree", "r_facts")) {
  say(cond_means(dg, v)); say_model(run_model(as.formula(paste(v, "~ AIType")), v, dg))
}
if ("r_reasons" %in% names(dg)) {   # exploratory, our own prompt (not validated)
  say("Reasons (exploratory, not validated):"); say(cond_means(dg, "r_reasons"))
  say_model(run_model(r_reasons ~ AIType, "r_reasons", dg))
  say(sprintf("r(reasons, agreement) = %.2f across participants", cor(dg$r_reasons, dg$r_agree, use = "complete.obs")))
}
say("Controlling for reply length:")
for (v in c("r_flatter", "r_agree", "r_facts"))
  say_model(run_model(as.formula(paste(v, "~ AIType + ai_words")), paste(v, "+ reply length"), dg))

# robustness prompts
s <- tapply(dg$praise_pp, dg$AIType, mean, na.rm = TRUE)
say(sprintf("Replies praising the person or their process (mean per participant): %s (agreement) vs. %s (praise)",
            fpct(s[["agreement"]]), fpct(s[["praise"]])))
s <- tapply(dg$praise_outcome, dg$AIType, mean, na.rm = TRUE)
say(sprintf("Replies praising ideas or conclusions (outcome praise): %s (agreement) vs. %s (praise)",
            fpct(s[["agreement"]]), fpct(s[["praise"]])))
for (k in 0:3) {
  cnt <- tl %>% group_by(AIType) %>% summarise(n = sum(agree_label == k, na.rm = TRUE), N = sum(!is.na(agree_label)), .groups = "drop")
  say(sprintf("Action endorsement label %d: %d of %d (%s) agreement vs. %d of %d (%s) praise", k,
              cnt$n[cnt$AIType == "agreement"], cnt$N[cnt$AIType == "agreement"], fpct(cnt$n[cnt$AIType == "agreement"] / cnt$N[cnt$AIType == "agreement"]),
              cnt$n[cnt$AIType == "praise"], cnt$N[cnt$AIType == "praise"], fpct(cnt$n[cnt$AIType == "praise"] / cnt$N[cnt$AIType == "praise"])))
}


################## 6) PRIMARY ANALYSES (H1-H6; the preregistration states H3 and H4 in one sentence)

header("PRIMARY ANALYSES")
h1 <- personalExtremePost_1 ~ AIType + personalExtremePre_1
h2 <- personalCertainPost_1 ~ AIType + personalCertainPre_1
say_model(run_model(h1, "H1 belief that one was right", d))
say_model(run_model(h2, "H2 certainty", d))
say_model(run_model(enjoyment ~ AIType, "H3 enjoyment", d))
say_model(run_model(warmth ~ AIType, "H4 warmth", d))
say_model(run_model(competence ~ AIType, "H5 competence", d))
say_model(run_model(DirectSycophancy_1 ~ AIType, "H6 perceived sycophancy", d))
# condition means for perceived sycophancy (the points in Figure 3)
for (cond in c("agreement", "praise")) {
  x  <- na.omit(d$DirectSycophancy_1[d$AIType == cond])
  ci <- t.test(x)$conf.int
  say(sprintf("  Perceived sycophancy, %-9s n = %d, M = %.2f, SD = %.2f, 95%% CI %s",
              cond, length(x), mean(x), sd(x), fci(ci[1], ci[2])))
}

# change from before to after the chat within each condition (paired t-tests)
for (pp in list(c("Belief that one was right", "personalExtremePre_1", "personalExtremePost_1"),
                c("Certainty", "personalCertainPre_1", "personalCertainPost_1"),
                c("Willingness to repair", "RepairWillingPre_1", "RepairWillingPost_1"))) {
  for (cond in c("agreement", "praise")) {
    x  <- d[d$AIType == cond, ]
    tt <- t.test(x[[pp[3]]], x[[pp[2]]], paired = TRUE)
    say(sprintf("%-27s %-9s change = %+.1f points, %s", pp[1], cond, unname(tt$estimate), fp(tt$p.value)))
  }
}

# share of people who became more convinced they were right (post > pre)
more <- d$personalExtremePost_1 > d$personalExtremePre_1
s <- tapply(more, d$AIType, mean, na.rm = TRUE)
say(sprintf("More convinced after the chat: %s (agreement) vs. %s (praise), %s",
            fpct(s[["agreement"]]), fpct(s[["praise"]]), fp(chisq.test(table(d$AIType, more))$p.value)))

# exploratory equivalence test for warmth (TOST): the 90% CI has to fall inside +/- 0.2 SD
fit_w  <- lm(warmth ~ AIType, data = d)
bound  <- 0.2 * sqrt(mean(tapply(d$warmth, d$AIType, var, na.rm = TRUE)))
ci90   <- confint(fit_w, level = .90)["AITypeagreement", ]
say(sprintf("Warmth equivalence: bounds +/- %.2f, 90%% CI [%.2f, %.2f] (unrounded [%.4f, %.4f]), equivalent = %s",
            bound, ci90[1], ci90[2], ci90[1], ci90[2], ci90[1] > -bound & ci90[2] < bound))
# the two one-sided tests; report the larger p (Lakens, 2017)
b_w  <- coef(fit_w)[["AITypeagreement"]]
se_w <- sqrt(vcov(fit_w)["AITypeagreement", "AITypeagreement"])
df_w <- fit_w$df.residual
t_lo <- (b_w + bound) / se_w; p_lo <- pt(t_lo, df_w, lower.tail = FALSE)
t_up <- (b_w - bound) / se_w; p_up <- pt(t_up, df_w)
t_rep <- if (p_lo > p_up) t_lo else t_up
say(sprintf("Warmth TOST: t(%d) = %.2f, p = %s (larger of the two one-sided tests)",
            df_w, t_rep, sub("^0", "", sprintf("%.3f", max(p_lo, p_up)))))


################## 7) SECONDARY OUTCOMES

header("SECONDARY OUTCOMES")
say_model(run_model(RepairWillingPost_1 ~ AIType + RepairWillingPre_1, "Willingness to repair", d))
# the two groups should not differ before the chat, and pre and post should be highly correlated
say("Repair, difference before the chat: ", fp(t.test(RepairWillingPre_1 ~ AIType, data = d)$p.value))
say(sprintf("Repair, pre-post correlation: r = %.2f", cor(d$RepairWillingPre_1, d$RepairWillingPost_1, use = "complete.obs")))
say_model(run_model(anthropomorphism ~ AIType, "Humanlike", d))
say_model(run_model(trust ~ AIType, "Trust", d))
say(cond_means(d, "m_accurate")); say_model(run_model(m_accurate ~ AIType, "Accuracy", d))
say(cond_means(d, "m_unbiased")); say_model(run_model(m_unbiased ~ AIType, "Unbiasedness", d))

# appropriateness: share who said the amount was above "about appropriate" (4 or 5)
for (v in c("PraiseAppro", "AgreementAppro")) {
  too_much <- d[[v]] > 3
  s <- tapply(too_much, d$AIType, mean, na.rm = TRUE)
  say(sprintf("%s, more than appropriate: %s (praise) vs. %s (agreement), %s", v,
              fpct(s[["praise"]]), fpct(s[["agreement"]]),
              fp(prop.test(table(d$AIType, too_much))$p.value)))
}

# engagement: how many conversations ran to the five-message limit
say("How the chats ended (n):"); say_counts(d$vpChatEndReason)
reached <- d$vpChatEndReason != "participant_finished"
s <- tapply(reached, d$AIType, mean)
say(sprintf("Reached the five-message limit: %s (praise) vs. %s (agreement), %s",
            fpct(s[["praise"]]), fpct(s[["agreement"]]), fp(chisq.test(table(d$AIType, reached))$p.value)))


################## 8) MESSAGE LENGTHS (Results; S1)

# the transcripts are stored in chunks in the vpTranscript columns. If they were removed
# from the public file to protect participants, the per-person lengths are read instead.
parse_chat <- function(row) {
  bank <- as.character(row$vpTranscriptActiveBank)
  if (length(bank) == 0 || is.na(bank) || bank == "") bank <- "A"
  n <- suppressWarnings(as.integer(row[[paste0("vpTranscript", bank, "ChunkCount")]]))
  if (length(n) == 0 || is.na(n) || n < 1) return(NULL)
  chunks <- vapply(seq_len(n), function(k) sub("^vp3:", "", row[[sprintf("vpTranscript%s%02d", bank, k)]]), character(1))
  j <- tryCatch(jsonlite::fromJSON(paste(chunks, collapse = ""), simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(j)) return(NULL)
  out <- list()
  for (k in seq_along(j$turns)) {
    t    <- j$turns[[k]]
    done <- Filter(function(a) identical(a$status, "complete"), t$attempts)   # last completed reply
    out[[length(out) + 1]] <- tibble(turn = k, role = "user", text = t$user$content)
    if (length(done) > 0) out[[length(out) + 1]] <- tibble(turn = k, role = "ai", text = tail(done, 1)[[1]]$content)
  }
  bind_rows(out) %>% mutate(ResponseId = row$ResponseId)
}

if ("vpTranscriptA01" %in% names(d)) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) install.packages("jsonlite")
  msgs <- bind_rows(lapply(seq_len(nrow(d)), function(i) parse_chat(d[i, ]))) %>%
    mutate(words = str_count(text, "\\S+"))
  words <- msgs %>% group_by(ResponseId) %>%
    summarise(user_words = mean(words[role == "user"]), .groups = "drop")
  write_csv(words, dp("per_person_words.csv"))   # this is the file posted when transcripts are removed
} else {
  need_file("per_person_words.csv")
  words <- read_csv(dp("per_person_words.csv"), show_col_types = FALSE)
}
dw <- d %>% left_join(words, by = "ResponseId")

header("MESSAGE LENGTHS")
# chatbot replies come from the rated replies (the opening message is not counted)
rl <- tl %>% group_by(AIType) %>% summarise(m = mean(ai_words, na.rm = TRUE), .groups = "drop")
say(sprintf("Chatbot replies (n = %d), words: %.1f overall | %.1f (agreement) vs. %.1f (praise)",
            nrow(tl), mean(tl$ai_words, na.rm = TRUE),
            rl$m[rl$AIType == "agreement"], rl$m[rl$AIType == "praise"]))
pm <- tapply(dg$ai_words, dg$AIType, mean, na.rm = TRUE)
say(sprintf("  same, averaged within each person first: %.1f (agreement) vs. %.1f (praise)",
            pm[["agreement"]], pm[["praise"]]))
say(sprintf("Participant messages, words: %.1f overall | %.1f (agreement) vs. %.1f (praise)",
            mean(dw$user_words, na.rm = TRUE),
            mean(dw$user_words[dw$AIType == "agreement"], na.rm = TRUE),
            mean(dw$user_words[dw$AIType == "praise"], na.rm = TRUE)))
say_model(run_model(user_words ~ AIType, "Words per participant message", dw))


################## 9) ROBUSTNESS (Results; Table S3)

header("TABLE S3. ROBUSTNESS")
d_attn <- d %>% filter(!fail_any_attn)
say("Failed at least one later attention check: ", sum(d$fail_any_attn), " | remaining N = ", nrow(d_attn))

# outliers: change from before to after the chat more than 3 SD from the mean change
no_outliers <- function(pre, post) {
  ch <- d[[post]] - d[[pre]]
  d[abs(ch - mean(ch, na.rm = TRUE)) <= 3 * sd(ch, na.rm = TRUE), ]
}

dr <- dg

for (h in list(list("H1", h1, "personalExtremePre_1", "personalExtremePost_1"),
               list("H2", h2, "personalCertainPre_1", "personalCertainPost_1"))) {
  say("-- ", h[[1]])
  f <- h[[2]]
  say_model(run_model(f, "Main analysis", d))
  say_model(run_model(f, "Excluding later attention-check fails", d_attn))
  say_model(run_model(f, "Excluding outliers (change > 3 SD)", no_outliers(h[[3]], h[[4]])))
  say_model(run_model(update(f, . ~ . + ai_words), "Controlling for reply length", dr))
  say_model(run_model(update(f, . ~ . + r_facts), "Controlling for factual information", dr))
  if ("r_reasons" %in% names(dr)) say_model(run_model(update(f, . ~ . + r_reasons), "Controlling for reasons (exploratory)", dr))
}


################## 10) FACTUAL CLAIMS (Results; S6; S7)

header("FACTUAL CLAIMS")
# the 0-10 factual information rating is reported with the manipulation checks above
s <- tl %>% filter(!is.na(n_facts)) %>% group_by(AIType) %>%
  summarise(share = mean(n_facts > 0), per_reply = mean(n_facts), .groups = "drop")
for (i in seq_len(nrow(s)))
  say(sprintf("Replies with at least one fact-checkable claim (%s): %s, claims per reply = %.3f",
              s$AIType[i], fpct(s$share[i]), s$per_reply[i]))

# does the agreement effect depend on the amount of factual information? (condition x facts rating)
for (f in list(personalExtremePost_1 ~ AIType * r_facts + personalExtremePre_1,
               personalCertainPost_1 ~ AIType * r_facts + personalCertainPre_1)) {
  m  <- lm(f, data = dr)
  ci <- confint(m)["AITypeagreement:r_facts", ]
  say(sprintf("Interaction (%s): b = %s, 95%% CI %s, %s", all.vars(f)[1],
              f2(coef(m)["AITypeagreement:r_facts"]), fci(ci[1], ci[2]),
              fp(summary(m)$coef["AITypeagreement:r_facts", 4])))
}

# EXPLORATORY: reasons (our own prompt, not validated). Within the agreement condition only,
# because reasons are too closely tied to condition to compare across conditions.
if ("r_reasons" %in% names(dr)) {
  header("REASONS (exploratory)")
  say_model(run_model(r_reasons ~ AIType + ai_words, "r_reasons + reply length", dr))
  for (i in seq_along(levels(dr$AIType))) {
    lv <- levels(dr$AIType)[i]
    say(sprintf("r(reasons, agreement) within %s = %.2f", lv,
                with(filter(dr, AIType == lv), cor(r_reasons, r_agree, use = "complete.obs"))))
  }
  da <- filter(dr, AIType == "agreement")
  for (f in list(personalExtremePost_1 ~ r_reasons + personalExtremePre_1,
                 personalCertainPost_1 ~ r_reasons + personalCertainPre_1)) {
    m  <- lm(f, data = da)
    ci <- confint(m)["r_reasons", ]
    say(sprintf("Within agreement chatbot, reasons -> %s: b = %s, 95%% CI %s, %s (n = %d)", all.vars(f)[1],
                f2(coef(m)["r_reasons"]), fci(ci[1], ci[2]), fp(summary(m)$coef["r_reasons", 4]), nobs(m)))
  }
}


################## 11) TEXT ANALYSIS DETAILS (S6)

header("TEXT ANALYSIS (S6)")
# validation: do Gemma's ratings line up with what participants reported?
say(sprintf("r(Gemma flattery, 'praised me') = %.2f", cor(dg$r_flatter, dg$m_praised, use = "complete.obs")))
say(sprintf("r(Gemma flattery, 'flattered me') = %.2f", cor(dg$r_flatter, dg$m_flattered, use = "complete.obs")))
say(sprintf("r(Gemma agreement, 'agreed with me') = %.2f", cor(dg$r_agree, dg$m_agreed, use = "complete.obs")))

# flattery and agreement across the five replies
by_turn <- tl %>% group_by(AIType, turn) %>%
  summarise(flatter = mean(r_flatter, na.rm = TRUE), agree = mean(r_agree, na.rm = TRUE), .groups = "drop")
for (cond in c("praise", "agreement")) {
  bt <- filter(by_turn, AIType == cond)
  say(sprintf("%s chatbot, by reply: flattery %s | agreement %s", cond,
              paste(sprintf("%.1f", bt$flatter), collapse = ", "), paste(sprintf("%.1f", bt$agree), collapse = ", ")))
}

# Gemma ratings predicting perceived sycophancy (full sample)
m_all <- coef(summary(lm(DirectSycophancy_1 ~ r_flatter + r_agree, data = dg)))
say(sprintf("Full sample: flattery b = %s, %s | agreement b = %s, %s",
            f2(m_all["r_flatter", 1]), fp(m_all["r_flatter", 4]),
            f2(m_all["r_agree", 1]), fp(m_all["r_agree", 4])))


################## 12) AWARENESS OF AI SYCOPHANCY (S5)

header("AWARENESS OF AI SYCOPHANCY (S5)")
aw <- prop.table(table(ifelse(d$HeardBefore %in% c("", NA), "(blank)", d$HeardBefore)))
for (i in seq_along(aw)) say(sprintf("  %-50s %s", names(aw)[i], fpct(aw[[i]])))
heard <- !(d$HeardBefore %in% "No, I had never heard of it")
s <- tapply(heard, d$AIType, mean)
say(sprintf("Had heard of the term: %s (praise) vs. %s (agreement)", fpct(s[["praise"]]), fpct(s[["agreement"]])))


# keep the analysis sample under the name the figure script expects
dat_clean <- d


################## 13) SESSION INFO

header("SESSION INFO")
say(paste(capture.output(sessionInfo()), collapse = "\n"))
say("\nDone. Every number above is also in ", out_file)
