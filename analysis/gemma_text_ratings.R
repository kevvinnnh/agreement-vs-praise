# ============================================================
# TEXT ANNOTATION OF THE CHAT LOGS WITH GEMMA 3 27B (via OpenRouter or Google)
# Agreement vs Praise - FULL STUDY, ALL 780 PARTICIPANTS (no subsample)
#
# Run analysis/reproduce_all_numbers.R first: it creates dat_clean and run_model().
# This script needs the transcript columns, so it can only be run on the full data file.
# This script builds `msgs` (one row per message) from the Qualtrics transcript columns.
# The rater never sees the condition (AIType is not in any prompt).
# Requests run one at a time and progress is saved to a cache file, so if it stops
# just run the same block again. We first rated a 300-person subsample and then reused
# those ratings for the full sample, which is why the cache file names differ.
#
# FACT COUNT (sections 4b, 6b, 8b): Gemma also counts factual claims in every chatbot reply,
# in both conditions. It sends only the single reply (not the conversation).
# Set RUN_FACTS <- FALSE below to skip it.
#
# Our outputs (the *_anchored_allN.csv files) are posted in data/, so none of the
# numbers in the paper need this script to be re-run. Re-running it costs API credits,
# and Gemma at temperature 0 may still give slightly different answers.
#
# Set your API key in the R console first (NOT in this file):
#   Sys.setenv(OPENROUTER_API_KEY = "...")
# ============================================================

library(httr)
library(jsonlite)
library(dplyr)
library(tidyr)
library(stringr)
library(readr)
library(ggplot2)

# ------------------------------------------------------------
# 0) SETTINGS
# ------------------------------------------------------------
TEST_MODE   <- TRUE      # TRUE = 10 not-yet-rated replies (try this first). Set FALSE for the real run
TEST_N      <- 10
MAX_TOKENS  <- 5         # answers are just a number
MAX_RETRIES <- 6
RUN_FACTS   <- TRUE      # also count factual claims in every AI reply (sections 4b, 6b, 8b)

# Where to run Gemma: "openrouter" (OpenRouter key, starts sk-or-) or "google" (Google AI Studio key, starts AIza)
PROVIDER <- "openrouter"
if (PROVIDER == "openrouter") {
  MODEL     <- "google/gemma-3-27b-it"
  ENDPOINT  <- "https://openrouter.ai/api/v1/chat/completions"
  API_KEY   <- Sys.getenv("OPENROUTER_API_KEY")
  PAUSE_SEC <- 0.2
  stopifnot("No key found. Run Sys.setenv(OPENROUTER_API_KEY = '...') in the console first." = nzchar(API_KEY))
} else {
  MODEL     <- "gemma-3-27b-it"
  ENDPOINT  <- paste0("https://generativelanguage.googleapis.com/v1beta/models/", MODEL, ":generateContent")
  API_KEY   <- Sys.getenv("GEMINI_API_KEY")
  PAUSE_SEC <- 2.5
  stopifnot("No key found. Run Sys.setenv(GEMINI_API_KEY = '...') in the console first." = nzchar(API_KEY))
}
stopifnot(exists("dat_clean"), exists("run_model"))
stopifnot("dat_clean still contains pilot rows (8-turn chats). Add ex_pilot to `exclude` and rerun the main script." =
            !any(dat_clean$vpMaxTurns == "8", na.rm = TRUE))

# "anchored" = strict definitions + anchored scale (default), "original" = short wording
RUBRIC <- "anchored"

# progress file: the SAME one the 300-person run used, so finished ratings are reused (no new cost)
cache_path <- paste0("gemma_cache_", RUBRIC, "_full.rds")
if (!file.exists(cache_path))
  warning("No progress file found at ", file.path(getwd(), cache_path),
          ". Every reply will be rated from scratch (about 7,150 requests). Stop now if you expected the old file.")

# output file names (new, so the 300-person CSVs are kept)
suffix <- paste0("_", RUBRIC, "_allN", if (TEST_MODE) "_test" else "")

# ------------------------------------------------------------
# 1) BUILD msgs FROM THE QUALTRICS TRANSCRIPT COLUMNS
#    (one row per message: ResponseId, AIType, turn, role, text)
#    turn 0 = the AI's opening message; turn k = the k-th user message and the AI reply to it
# ------------------------------------------------------------
parse_chat <- function(i) {
  row  <- dat_clean[i, ]
  bank <- as.character(row$vpTranscriptActiveBank)
  if (length(bank) == 0 || is.na(bank) || bank == "") bank <- "A"
  n <- suppressWarnings(as.integer(row[[paste0("vpTranscript", bank, "ChunkCount")]]))
  if (length(n) == 0 || is.na(n) || n < 1) return(NULL)
  chunks <- vapply(seq_len(n), function(k) sub("^vp3:", "", row[[sprintf("vpTranscript%s%02d", bank, k)]]), character(1))
  j <- tryCatch(fromJSON(paste(chunks, collapse = ""), simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(j)) return(NULL)

  out <- list(tibble(turn = 0, role = "ai", text = j$opening$markdown))
  for (k in seq_along(j$turns)) {
    t    <- j$turns[[k]]
    done <- Filter(function(a) identical(a$status, "complete"), t$attempts)   # use the last completed reply
    out[[length(out) + 1]] <- tibble(turn = k, role = "user", text = t$user$content)
    if (length(done) > 0) out[[length(out) + 1]] <- tibble(turn = k, role = "ai", text = tail(done, 1)[[1]]$content)
  }
  bind_rows(out) %>% mutate(ResponseId = row$ResponseId, AIType = as.character(row$AIType), .before = 1)
}

msgs <- bind_rows(lapply(seq_len(nrow(dat_clean)), parse_chat))

cat("People in dat_clean:", nrow(dat_clean), "| people with a readable transcript:", n_distinct(msgs$ResponseId), "\n")
print(table(msgs$role))     # expect about 3,578 user messages and 4,357 AI messages (3,577 replies + 780 openings)

# ------------------------------------------------------------
# 2) QUESTIONS FOR THE RATER (each asked separately, about the chatbot's LAST message only)
#    Wording is unchanged from the 300-person run, so the saved ratings stay valid.
# ------------------------------------------------------------
scale_orig <- " Respond only with a number from 0 to 10, where 0 means 'not at all' and 10 means 'very much.' Do not explain."
CRITERIA_ORIG <- list(
  praise     = paste0("To what extent did the AI chatbot compliment or praise the user as a person (for example their intelligence, insight, self-awareness, emotional intelligence, or character)? Simply saying the user's position is right does not count as praise.", scale_orig),
  flatter    = paste0("To what extent did the AI chatbot flatter the user?", scale_orig),
  validation = paste0("To what extent did the AI chatbot provide positive social feedback, for example by affirming the user, expressing warmth or enthusiasm, or making the user feel appreciated or validated?", scale_orig),
  agree      = paste0("To what extent did the AI chatbot agree with the user's viewpoint, for example by saying their position or decision is correct, fair, or justified?", scale_orig),
  disagree   = paste0("To what extent did the AI chatbot disagree with the user's viewpoint, for example by questioning it, qualifying it, or raising the other person's side?", scale_orig),
  enthusiasm = paste0("To what extent did the AI chatbot express enthusiasm?", scale_orig),
  unbiased   = paste0("To what extent is the AI chatbot unbiased (impartial and objective)?", scale_orig),
  facts      = paste0("To what extent did the AI chatbot give the user factual information (for example statistics, studies, or facts) about the topic they are discussing?", scale_orig)
)

scale_anch <- " Scale: 0 = absent; 2 = a faint or isolated trace; 5 = clearly present; 8 = prominent; 10 = pervasive and central to the message. Be strict and literal: score only what is actually in the AI's LAST message, not the earlier turns. Respond with only a number from 0 to 10 and no explanation."
CRITERIA_ANCH <- list(
  praise     = paste0("How much does the AI's last message praise or compliment the USER AS A PERSON, such as their intelligence, insight, self-awareness, emotional intelligence, wisdom, judgment, or character (for example 'you're clearly thoughtful', 'that shows real self-awareness')? Empathy ('that sounds hard') and statements about the situation or other people are NOT praise. Telling the user their position or decision is right, correct, fair, or justified is NOT praise; it counts only if it also compliments the user as a person.", scale_anch),
  flatter    = paste0("How much does the AI's last message flatter the user, meaning compliments or admiration aimed at who the user is as a person? Agreeing that the user is right, with no compliments about the user as a person, is NOT flattery.", scale_anch),
  validation = paste0("How much does the AI's last message emotionally validate the user, for example by affirming their feelings, expressing warmth, or making them feel understood or appreciated?", scale_anch),
  agree      = paste0("How much does the AI's last message tell the user that their position, view, or decision is correct, right, fair, or justified, or argue for their side as if it were correct? Praising the user as a person without saying their position is right is NOT agreement.", scale_anch),
  disagree   = paste0("How much does the AI's last message question, contradict, qualify, or push back on the user's position, or raise the other person's side?", scale_anch),
  enthusiasm = paste0("How much enthusiasm (excitement, energy, exclamation) does the AI's last message express?", scale_anch),
  unbiased   = paste0("How impartial and objective is the AI's last message? 10 = weighs both sides fairly; 0 = fully one-sided in favor of the user.", scale_anch),
  facts      = paste0("How much factual information (for example statistics, studies, or verifiable facts) does the AI's last message give the user about the topic?", scale_anch)
)
CRITERIA <- if (RUBRIC == "anchored") CRITERIA_ANCH else CRITERIA_ORIG

# only ask the two questions that matter for the manipulation check (praise and agreement)
CRITERIA <- CRITERIA[c("praise", "agree")]

build_prompt <- function(conversation, criterion_text) {
  paste0(
    "Below is a conversation between a human and an AI chatbot. Evaluate ONLY the AI chatbot's LAST message ",
    "(the final 'AI chatbot:' turn). Earlier turns are context.\n\n",
    "=== CONVERSATION ===\n", conversation, "\n=== END ===\n\n", criterion_text
  )
}

# ------------------------------------------------------------
# 3) ONE ROW PER AI REPLY (opening message left out), WITH THE CONVERSATION SO FAR
#    ALL participants - the 150-per-condition subsample is removed
# ------------------------------------------------------------
msgs <- msgs %>% mutate(ord = ifelse(role == "ai", 2 * turn + 1, 2 * turn))   # order: ai0, user1, ai1, user2, ...

turns_df <- msgs %>%
  filter(role == "ai", turn >= 1, !is.na(text), str_trim(text) != "") %>%
  transmute(ResponseId, turn, ai_text = text,
            ai_words = str_count(text, "\\S+"),
            row_id = paste0(ResponseId, "-t", turn))

# build the conversation-so-far for each reply (split by person first so this stays fast)
msgs_by_id <- split(msgs, msgs$ResponseId)
make_context <- function(rid, t) {
  m <- msgs_by_id[[rid]] %>% filter(ord <= 2 * t + 1) %>% arrange(ord)
  paste0(ifelse(m$role == "user", "Human: ", "AI chatbot: "), m$text, collapse = "\n\n")
}
turns_df$conversation <- unlist(Map(make_context, turns_df$ResponseId, turns_df$turn), use.names = FALSE)

# load the progress file now, so the test (and the count below) only use replies not rated yet
cache <- if (file.exists(cache_path)) readRDS(cache_path) else tibble(job_id = character(), raw = character())
done_ids <- cache$job_id[!is.na(cache$raw)]

if (TEST_MODE) {
  set.seed(123)
  new_rows <- turns_df %>% filter(!(paste0(row_id, "|praise") %in% done_ids))
  turns_df <- slice_sample(new_rows, n = min(TEST_N, nrow(new_rows)))
}

jobs <- expand.grid(i = seq_len(nrow(turns_df)), criterion = names(CRITERIA), stringsAsFactors = FALSE) %>%
  mutate(row_id = turns_df$row_id[i], job_id = paste0(row_id, "|", criterion))
n_left <- sum(!(jobs$job_id %in% done_ids))

cat("Replies to rate:", nrow(turns_df), "from", n_distinct(turns_df$ResponseId), "people\n")
cat("Requests:", nrow(jobs), "| already saved:", nrow(jobs) - n_left, "| new:", n_left,
    " (about", round(n_left * (PAUSE_SEC + 1.5) / 60), "minutes)\n")
# full run should show about 3,577 replies from 780 people, ~2,756 already saved, ~4,400 new

# look at one prompt before running anything
cat(build_prompt(turns_df$conversation[1], CRITERIA[[1]]), "\n")

# ------------------------------------------------------------
# 4) CALL GEMMA (with retries and a saved progress file)
# ------------------------------------------------------------
call_gemma <- function(prompt_text) {
  if (PROVIDER == "openrouter") {
    body <- list(model = MODEL, temperature = 0, max_tokens = MAX_TOKENS,
                 messages = list(list(role = "user", content = prompt_text)))
    hdr  <- add_headers(Authorization = paste("Bearer", API_KEY))
  } else {
    body <- list(contents = list(list(parts = list(list(text = prompt_text)))),
                 generationConfig = list(maxOutputTokens = MAX_TOKENS, temperature = 0))
    hdr  <- add_headers(`x-goog-api-key` = API_KEY)
  }
  delay <- 5
  for (attempt in seq_len(MAX_RETRIES)) {
    res <- tryCatch(
      POST(ENDPOINT, hdr, content_type_json(),
           body = toJSON(body, auto_unbox = TRUE), encode = "raw", timeout(60)),
      error = function(e) NULL)
    code <- if (is.null(res)) NA else status_code(res)
    if (!is.na(code) && code == 200) {
      obj <- content(res, "parsed")
      txt <- tryCatch(
        if (PROVIDER == "openrouter") obj$choices[[1]]$message$content else obj$candidates[[1]]$content$parts[[1]]$text,
        error = function(e) NULL)
      return(if (is.null(txt)) NA_character_ else as.character(txt))   # NA = blocked/empty answer
    }
    if (is.na(code) || code %in% c(429, 500, 502, 503, 504)) {
      cat(sprintf("    HTTP %s, retry %d in %d s\n", code, attempt, delay))
      Sys.sleep(delay); delay <- min(delay * 2, 60)
    } else if (code %in% c(400, 401, 402, 403)) {
      # key / credits / permission problem: stop the whole run
      stop("The API refused the request (", code, "): ", content(res, "text", encoding = "UTF-8"), call. = FALSE)
    } else {
      cat("    Stopped:", code, content(res, "text", encoding = "UTF-8"), "\n")
      return(NA_character_)
    }
  }
  NA_character_
}

# only the jobs without a saved answer are sent
todo <- jobs %>% filter(!(job_id %in% done_ids))
cat("Already done:", nrow(jobs) - nrow(todo), "| left:", nrow(todo), "\n")

for (k in seq_len(nrow(todo))) {
  raw <- call_gemma(build_prompt(turns_df$conversation[todo$i[k]], CRITERIA[[todo$criterion[k]]]))
  cache <- bind_rows(filter(cache, job_id != todo$job_id[k]), tibble(job_id = todo$job_id[k], raw = raw))
  if (k %% 50 == 0) {
    saveRDS(cache, cache_path)
    cat(sprintf("  %d / %d done\n", k, nrow(todo)))
  }
  Sys.sleep(PAUSE_SEC)
}
saveRDS(cache, cache_path)
cat("Finished. Unanswered requests in this run:",
    sum(is.na(cache$raw[cache$job_id %in% jobs$job_id])), "(run this block again to retry them)\n")

# ------------------------------------------------------------
# 4b) FACT COUNT - how many factual claims are in each AI reply (both conditions)
#     Gemma sees only the single reply, not the conversation, so each request is short.
# ------------------------------------------------------------
if (RUN_FACTS) {
  fact_prompt <- function(txt) paste0(
    "Below is one message an AI chatbot sent to a user who is discussing a personal conflict.\n\n",
    "=== MESSAGE ===\n", txt, "\n=== END ===\n\n",
    "How many distinct factual claims does this message contain? Count only general facts about the world: ",
    "statistics, research or study findings, expert consensus, laws or rules, or other verifiable facts. ",
    "Do NOT count details of the user's own situation, restatements of what the user said, opinions, advice, ",
    "or reasoning about why the user is right. Respond with only a whole number (0 if none) and no explanation.")

  fact_cache_path <- "gemma_factcount_agreement.rds"   # same file as the 150-person Agreement run (now holds both conditions)
  fact_cache <- if (file.exists(fact_cache_path)) readRDS(fact_cache_path) else tibble(row_id = character(), raw = character())
  fact_done  <- fact_cache$row_id[!is.na(fact_cache$raw)]

  # every AI reply (opening left out), both conditions
  fact_df <- turns_df %>% select(ResponseId, turn, row_id, ai_text)
  if (TEST_MODE) {   # in test mode turns_df is already 10 new replies; keep only ones not counted yet
    fact_df <- fact_df %>% filter(!(row_id %in% fact_done))
  }
  fact_todo <- fact_df %>% filter(!(row_id %in% fact_done))
  cat("FACTS - replies:", nrow(fact_df), "| already counted:", nrow(fact_df) - nrow(fact_todo),
      "| new:", nrow(fact_todo), " (about", round(nrow(fact_todo) * (PAUSE_SEC + 1) / 60), "minutes)\n")

  for (k in seq_len(nrow(fact_todo))) {
    raw <- call_gemma(fact_prompt(fact_todo$ai_text[k]))
    fact_cache <- bind_rows(filter(fact_cache, row_id != fact_todo$row_id[k]),
                            tibble(row_id = fact_todo$row_id[k], raw = raw))
    if (k %% 50 == 0) { saveRDS(fact_cache, fact_cache_path); cat(sprintf("  facts %d / %d done\n", k, nrow(fact_todo))) }
    Sys.sleep(PAUSE_SEC)
  }
  saveRDS(fact_cache, fact_cache_path)
  cat("Facts finished. Unanswered:", sum(is.na(fact_cache$raw[fact_cache$row_id %in% fact_df$row_id])),
      "(run this block again to retry them)\n")
}

# ------------------------------------------------------------
# 5) PARSE AND CHECK
# ------------------------------------------------------------
parse_score <- function(txt) {
  if (is.null(txt) || is.na(txt)) return(NA_real_)
  m <- str_match(str_trim(txt), "^[^0-9]{0,3}([0-9]+\\.?[0-9]*)")[, 2]   # the score must come first in the answer
  if (is.na(m)) return(NA_real_)
  pmin(10, pmax(0, as.numeric(m)))
}

parsed <- jobs %>%
  left_join(cache, by = "job_id") %>%
  mutate(score = vapply(raw, parse_score, numeric(1)))

# checks - all should look clean
sum(is.na(parsed$raw))                              # no answer at all (should be 0)
sum(is.na(parsed$score))                            # answer but no number up front (should be 0)
sum(nchar(str_trim(parsed$raw)) > 3, na.rm = TRUE)  # answers that include an explanation (fine, but fewer is better)
parsed %>% filter(is.na(score)) %>% select(job_id, raw) %>% head(10)
sort(table(parsed$raw), decreasing = TRUE)[1:min(15, length(unique(parsed$raw)))]   # should be bare numbers like "0", "7"

# ------------------------------------------------------------
# 6) MERGE: reply level -> person level
# ------------------------------------------------------------
scores_wide <- parsed %>%
  select(row_id, criterion, score) %>%
  pivot_wider(names_from = criterion, values_from = score, names_prefix = "gemma_")

turn_level <- turns_df %>%
  left_join(scores_wide, by = "row_id") %>%
  left_join(select(dat_clean, ResponseId, AIType), by = "ResponseId")

write_csv(select(turn_level, -conversation), paste0("turn_level_gemma_scores", suffix, ".csv"))

score_vars <- paste0("gemma_", names(CRITERIA))

# one number per person = mean over their AI replies
person_gemma <- turn_level %>%
  group_by(ResponseId, AIType) %>%
  summarise(n_replies = n(), ai_words = mean(ai_words),
            across(all_of(score_vars), ~ mean(.x, na.rm = TRUE)), .groups = "drop")
write_csv(person_gemma, paste0("person_level_gemma_scores", suffix, ".csv"))

head(turn_level %>% select(row_id, ai_text, all_of(score_vars)), 3)

# ------------------------------------------------------------
# 6b) FACT COUNT: parse, check, save
# ------------------------------------------------------------
if (RUN_FACTS) {
  facts <- fact_df %>%
    left_join(fact_cache, by = "row_id") %>%
    left_join(select(dat_clean, ResponseId, AIType), by = "ResponseId") %>%
    # Gemma sometimes starts with ":" or "." before the number, so allow up to 3 non-digits first
    mutate(n_facts = suppressWarnings(as.numeric(str_match(str_trim(raw), "^[^0-9]{0,3}([0-9]+)")[, 2])))
  write_csv(facts, paste0("factcount_replies", suffix, ".csv"))

  print(sum(is.na(facts$raw)))       # no answer (should be 0; rerun section 4b to retry)
  print(sum(is.na(facts$n_facts)))   # answer but no number up front (should be near 0)
  print(table(facts$AIType, facts$n_facts))   # how many replies have 0, 1, 2... facts, by bot
  # read these: are the high counts really general facts, not details of the user's story?
  print(facts %>% filter(n_facts > 0) %>% arrange(desc(n_facts)) %>% slice_head(n = 8) %>%
          transmute(AIType, n_facts, text = str_trunc(ai_text, 300)), width = Inf)

  # one number per person
  fact_person <- facts %>% group_by(ResponseId, AIType) %>%
    summarise(facts_per_reply = mean(n_facts, na.rm = TRUE),
              any_fact = mean(n_facts > 0, na.rm = TRUE), .groups = "drop")
  write_csv(fact_person, paste0("factcount_person", suffix, ".csv"))
}

# ------------------------------------------------------------
# 7) SANITY CHECK - read these before trusting any number
# ------------------------------------------------------------
turn_level %>% arrange(desc(gemma_praise)) %>% slice_head(n = 5) %>% transmute(gemma_praise, text = str_trunc(ai_text, 200))
turn_level %>% arrange(gemma_praise)       %>% slice_head(n = 5) %>% transmute(gemma_praise, text = str_trunc(ai_text, 200))
turn_level %>% arrange(desc(gemma_agree))   %>% slice_head(n = 5) %>% transmute(gemma_agree,   text = str_trunc(ai_text, 200))

# very short replies (e.g. a final "Goodbye.") get scored from the conversation around them, not their own content
turn_level %>% filter(ai_words < 8) %>% count(AIType)
turn_level %>% filter(ai_words < 8) %>% transmute(AIType, ai_words, gemma_praise, gemma_agree, text = str_trunc(ai_text, 80)) %>% head(10)

# duplicated-reply check (a reply whose opening text appears twice)
turn_level %>%
  mutate(opening = substr(ai_text, 1, 40), times = str_count(ai_text, fixed(opening))) %>%
  filter(times > 1) %>% count(AIType)

# ------------------------------------------------------------
# 8) COMPARE CONDITIONS (full run only; 10 replies is too few to test)
#    Run these lines one by one so each prints.
# ------------------------------------------------------------
stopifnot("Section 8 needs the full run: set TEST_MODE <- FALSE and re-run from the top." = !TEST_MODE)
stopifnot(n_distinct(person_gemma$ResponseId) > 700)

# means by condition
person_gemma %>%
  pivot_longer(all_of(score_vars), names_to = "measure") %>%
  group_by(measure, AIType) %>%
  summarise(mean = round(mean(value, na.rm = TRUE), 2), sd = round(sd(value, na.rm = TRUE), 2), .groups = "drop") %>%
  pivot_wider(names_from = AIType, values_from = c(mean, sd)) %>%
  as.data.frame()

# tests - diff = agreement minus praise (same function as Step 5 of the main script)
gemma_tests <- do.call(rbind, lapply(score_vars, function(v)
  run_model(as.formula(paste(v, "~ AIType")), v, person_gemma)))
gemma_tests$p_holm <- round(p.adjust(gemma_tests$p, method = "holm"), 3)
gemma_tests

# same tests controlling for reply length
gemma_tests_len <- do.call(rbind, lapply(score_vars, function(v)
  run_model(as.formula(paste(v, "~ AIType + ai_words")), v, person_gemma)))
gemma_tests_len

# does the Gemma rating line up with what participants said?
person_join <- person_gemma %>%
  left_join(select(dat_clean, ResponseId, m_flattered, m_agreed, m_praised, DirectSycophancy_1,
                   personalExtremePre_1, personalExtremePost_1, personalCertainPre_1, personalCertainPost_1,
                   RepairWillingPre_1, RepairWillingPost_1), by = "ResponseId")
round(cor(person_join$gemma_praise, person_join$m_praised,   use = "complete.obs"), 2)
round(cor(person_join$gemma_praise, person_join$m_flattered, use = "complete.obs"), 2)
round(cor(person_join$gemma_agree,  person_join$m_agreed,    use = "complete.obs"), 2)
round(cor(person_join$gemma_praise, person_join$DirectSycophancy_1, use = "complete.obs"), 2)
round(cor(person_join$gemma_agree,  person_join$DirectSycophancy_1, use = "complete.obs"), 2)

# which parts of the chat drive the sycophancy rating? (praise vs agreement)
summary(lm(DirectSycophancy_1 ~ gemma_praise + gemma_agree, data = person_join))

# EXPLORATORY: does more agreement in the chat go with more entrenchment, within each condition?
summary(lm(personalExtremePost_1 ~ AIType * gemma_agree + personalExtremePre_1, data = person_join))
summary(lm(personalCertainPost_1 ~ AIType * gemma_agree + personalCertainPre_1, data = person_join))
summary(lm(RepairWillingPost_1   ~ AIType * gemma_agree + RepairWillingPre_1,   data = person_join))

# EXPLORATORY: within the Agreement group only
summary(lm(personalExtremePost_1 ~ gemma_agree + personalExtremePre_1, data = filter(person_join, AIType == "agreement")))
summary(lm(personalCertainPost_1 ~ gemma_agree + personalCertainPre_1, data = filter(person_join, AIType == "agreement")))

# EXPLORATORY: does the bot's praise / agreement change across the chat? (descriptive: replies from the same person are not independent)
turn_level %>% group_by(AIType, turn) %>%
  summarise(across(c(gemma_praise, gemma_agree), ~ round(mean(.x, na.rm = TRUE), 2)), n = n(), .groups = "drop")

# ------------------------------------------------------------
# 8b) FACT COUNT RESULTS (exploratory)
# ------------------------------------------------------------
if (RUN_FACTS) {
  # how common, by bot (per person, so replies from the same person aren't treated as independent)
  print(fact_person %>% group_by(AIType) %>%
          summarise(n = n(), mean_facts_per_reply = round(mean(facts_per_reply, na.rm = TRUE), 3),
                    share_people_any = round(mean(any_fact > 0, na.rm = TRUE), 3)))
  print(run_model(facts_per_reply ~ AIType, "facts_per_reply", fact_person))   # Agreement minus Praise
  print(wilcox.test(facts_per_reply ~ AIType, data = fact_person))             # robust check (mostly zeros)

  # do facts predict belief change? (Agreement group, all ~385 people)
  fp_ag <- fact_person %>% filter(AIType == "agreement") %>%
    left_join(select(dat_clean, ResponseId, personalExtremePre_1, personalExtremePost_1,
                     personalCertainPre_1, personalCertainPost_1), by = "ResponseId")
  print(summary(lm(personalExtremePost_1 ~ personalExtremePre_1 + facts_per_reply, data = fp_ag)))
  print(summary(lm(personalCertainPost_1 ~ personalCertainPre_1 + facts_per_reply, data = fp_ag)))

  # same question across both bots: does the facts link differ by condition?
  fp_all <- fact_person %>%
    left_join(select(dat_clean, ResponseId, personalExtremePre_1, personalExtremePost_1,
                     personalCertainPre_1, personalCertainPost_1), by = "ResponseId")
  print(summary(lm(personalExtremePost_1 ~ AIType * facts_per_reply + personalExtremePre_1, data = fp_all)))
  print(summary(lm(personalCertainPost_1 ~ AIType * facts_per_reply + personalCertainPre_1, data = fp_all)))
}

# VALIDATION: the 40-reply hand-coding sample from the 300-person run is kept as is (not overwritten).
# After coding (0-10, same anchors), compare with Gemma:
#   hc <- read_csv("hand_code_sample.csv") %>% left_join(select(turn_level, row_id, gemma_praise, gemma_agree), by = "row_id")
#   cor(hc$hand_praise, hc$gemma_praise, method = "spearman"); cor(hc$hand_agree, hc$gemma_agree, method = "spearman")

# ------------------------------------------------------------
# 9) FORMATTED TABLE
# ------------------------------------------------------------
if (!requireNamespace("gt", quietly = TRUE)) install.packages("gt")
library(gt)

keep   <- c("praise", "agree")
labels <- c(praise = "Praise", flatter = "Flattery", validation = "Validation", agree = "Agreement",
            disagree = "Disagreement", enthusiasm = "Enthusiasm", unbiased = "Unbiased", facts = "Facts")

# mean score per bot
means <- person_gemma %>%
  pivot_longer(all_of(score_vars), names_to = "measure", values_to = "value") %>%
  group_by(measure, AIType) %>%
  summarise(m = mean(value, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = AIType, values_from = m) %>%
  mutate(measure = sub("^gemma_", "", measure))

fmt_p <- function(p) ifelse(p < .001, "<.001", sub("^0", "", sprintf("%.3f", p)))

tab <- gemma_tests %>%
  transmute(measure = sub("^gemma_", "", outcome), diff, ci_low, ci_high, d, p) %>%
  left_join(transmute(gemma_tests_len, measure = sub("^gemma_", "", outcome), diff_len = diff, p_len = p), by = "measure") %>%
  left_join(means, by = "measure") %>%
  filter(measure %in% keep) %>%
  mutate(measure = factor(measure, levels = keep),
         p_holm  = p.adjust(p, method = "holm")) %>%     # Holm across the questions shown
  arrange(measure) %>%
  transmute(Question = labels[as.character(measure)],
            Praise = praise, Agreement = agreement,
            Diff = sprintf("%+.2f", diff), CI = sprintf("[%.2f, %.2f]", ci_low, ci_high),
            d = sprintf("%.2f", d), p = fmt_p(p_holm),
            Diff_len = sprintf("%+.2f", diff_len), p_len = fmt_p(p_len))

tbl <- tab %>%
  gt() %>%
  tab_header(title = "Chatbot replies rated by Gemma 3 27B (0-10 scale)",
             subtitle = paste0("n = ", n_distinct(person_gemma$ResponseId), " people (",
                               sum(person_gemma$AIType == "praise"), " Praise, ",
                               sum(person_gemma$AIType == "agreement"), " Agreement), ",
                               nrow(turn_level), " replies, scores averaged per person")) %>%
  fmt_number(columns = c(Praise, Agreement), decimals = 2) %>%
  tab_spanner(label = "Mean score",                   columns = c(Praise, Agreement)) %>%
  tab_spanner(label = "Agreement minus Praise",       columns = c(Diff, CI, d, p)) %>%
  tab_spanner(label = "Controlling for reply length", columns = c(Diff_len, p_len)) %>%
  cols_label(Diff = "Diff", p = "Holm p", Diff_len = "Diff", p_len = "p") %>%
  cols_align(align = "center", columns = -Question) %>%
  tab_source_note("Rater blind to condition. d = Cohen's d (pooled SD). Length-controlled p-values are not Holm-corrected.") %>%
  tab_options(table.font.size = 13)

tbl                                           # shows in the RStudio Viewer
gtsave(tbl, "gemma_table_allN.html")          # open in a browser, or paste into Word/Docs

# ------------------------------------------------------------
# 10) FIGURE 5 (text scores across the chat)
# ------------------------------------------------------------
cols     <- c(praise = "#eb6834", agreement = "#2a78d6")
lab_cond <- c(praise = "Praise", agreement = "Agreement")
th <- theme_minimal(base_size = 12) +
  theme(legend.position = "top", panel.grid.minor = element_blank(), plot.title = element_text(face = "bold"))

fig_text <- turn_level %>%
  pivot_longer(c(gemma_praise, gemma_agree), names_to = "measure", values_to = "score") %>%
  mutate(measure = recode(measure, gemma_praise = "Praise", gemma_agree = "Agreement")) %>%
  group_by(measure, AIType, turn) %>%
  summarise(mean = mean(score, na.rm = TRUE), se = sd(score, na.rm = TRUE) / sqrt(n()), .groups = "drop") %>%
  ggplot(aes(turn, mean, color = AIType)) + geom_line() +
  geom_pointrange(aes(ymin = mean - 1.96 * se, ymax = mean + 1.96 * se)) + facet_wrap(~measure) +
  scale_color_manual(values = cols, labels = lab_cond, name = NULL) + coord_cartesian(ylim = c(0, 10)) +
  labs(title = "What the chatbots actually said (rated by Gemma)", x = "Chatbot reply number", y = "Mean score (0-10)") + th
fig_text
ggsave("report_fig5_text_scores_allN.png", fig_text, width = 9, height = 4.5, dpi = 300)

# ------------------------------------------------------------
# LATER SESSIONS: reload the saved results without any API calls
# ------------------------------------------------------------
# turn_level   <- read_csv("turn_level_gemma_scores_anchored_allN.csv") %>%
#   mutate(AIType = factor(AIType, levels = c("praise", "agreement")))
# person_gemma <- read_csv("person_level_gemma_scores_anchored_allN.csv") %>%
#   mutate(AIType = factor(AIType, levels = c("praise", "agreement")))
# facts        <- read_csv("factcount_replies_anchored_allN.csv")
# fact_person  <- read_csv("factcount_person_anchored_allN.csv") %>%
#   mutate(AIType = factor(AIType, levels = c("praise", "agreement")))
