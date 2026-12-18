# Removes the chatbot reply text from the Gemma output files before posting.
# The replies often repeat details from participants' conflicts, so only the
# ratings are posted. Run this in the folder with the Gemma files; it writes
# cleaned copies to a public/ folder.
library(readr); library(dplyr)
dir.create("public", showWarnings = FALSE)

read_csv("turn_level_gemma_scores_anchored_allN.csv", show_col_types = FALSE) %>%
  select(ResponseId, AIType, turn, ai_words, gemma_praise, gemma_agree) %>%
  write_csv("public/turn_level_gemma_scores_anchored_allN.csv")

read_csv("factcount_replies_anchored_allN.csv", show_col_types = FALSE) %>%
  select(ResponseId, AIType, turn, n_facts) %>%
  write_csv("public/factcount_replies_anchored_allN.csv")

# these two have no text, but copy them so everything is in one place
file.copy("person_level_gemma_scores_anchored_allN.csv", "public/", overwrite = TRUE)
file.copy("factcount_person_anchored_allN.csv", "public/", overwrite = TRUE)

# check that no text column is left
for (f in list.files("public", full.names = TRUE)) {
  x <- read_csv(f, show_col_types = FALSE)
  long_text <- names(x)[sapply(x, function(v) is.character(v) && max(nchar(v), na.rm = TRUE) > 40)]
  cat(basename(f), ":", nrow(x), "rows |", if (length(long_text)) paste("CHECK:", long_text) else "no text columns", "\n")
}
