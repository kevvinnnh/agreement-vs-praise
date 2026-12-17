# Data

Our scripts read these files from this folder.

| File | What it has |
|---|---|
| `agreevpra.csv` | Our Qualtrics export for the full study, with identifying columns removed (see below). It keeps the two header rows that Qualtrics adds. |
| `person_level_gemma_scores_anchored_allN.csv` | Gemma 3 27B's praise and agreement ratings, averaged for each participant |
| `turn_level_gemma_scores_anchored_allN.csv` | Gemma 3 27B's ratings for each chatbot reply (3,577 replies) |
| `factcount_replies_anchored_allN.csv` | Gemma 3 27B's count of factual claims in each chatbot reply |
| `factcount_person_anchored_allN.csv` | The number of factual claims per reply, averaged for each participant |
| `per_person_words.csv` | The average number of words in each participant's messages. You only need this file if the transcript columns are removed from `agreevpra.csv`. `reproduce_all_numbers.R` makes it when the transcripts are there. |

## How we de-identified the data

`analysis/make_public_data.py` builds `agreevpra.csv` from the raw Qualtrics export. It keeps the 826 responses from the full study (previews and the October pilot are dropped) and removes:

- Prolific IDs, browser information, and the end and recorded dates
- All free text: conflict descriptions, chat transcripts, comments, definitions of sycophancy, technical problem descriptions, and "other" write-ins for gender and race
- The chatbot system prompts, which contain each participant's conflict description
- Chatbot keys, session IDs, and transcript hashes

Before the transcripts are removed, the script saves the average number of words in each participant's messages to `per_person_words.csv`. Qualtrics did not record IP addresses or locations.

`analysis/strip_gemma_text.R` removes the chatbot reply text from the Gemma files, because the replies often repeat details from participants' conflicts. Only the ratings are posted.
