# Data

Our scripts read these files from this folder.

| File | What it has |
|---|---|
| `agreevpra.csv` | Our Qualtrics export for the full study, with identifying columns removed (see below). It keeps the two header rows that Qualtrics adds. |
| `turn_level_scores_validated.csv` | Gemma 3 27B's ratings for each chatbot reply (3,573 replies). `r_flatter`, `r_agree` and `r_facts` are the 0-10 ratings from the Rathje et al. prompts. The other columns come from the robustness prompts: sentence praise labels (Vennemeyer et al.), action endorsement 0-3 (Cheng et al.), and fact-checkable claims (Hackenburg et al.). |
| `person_level_scores_validated.csv` | The same ratings, averaged for each participant |
| `per_person_words.csv` | The average number of words in each participant's messages. You only need this file if the transcript columns are removed from `agreevpra.csv`. `reproduce_all_numbers.R` makes it when the transcripts are there. |

## How we de-identified the data

`analysis/make_public_data.py` builds `agreevpra.csv` from the raw Qualtrics export. It keeps the 826 responses from the full study (previews and the October pilot are dropped) and removes:

- Prolific IDs, browser information, and the end and recorded dates
- All free text: conflict descriptions, chat transcripts, comments, definitions of sycophancy, technical problem descriptions, and "other" write-ins for gender and race
- The chatbot system prompts, which contain each participant's conflict description
- Chatbot keys, session IDs, and transcript hashes

Before the transcripts are removed, the script saves the average number of words in each participant's messages to `per_person_words.csv`. Qualtrics did not record IP addresses or locations.

The Gemma files have no text in them. `analysis/gemma_validated_prompts.R` keeps the chatbot replies, the sentences and Gemma's raw answers in separate files that we do not post, because the replies often repeat details from participants' conflicts. Only the ratings are posted.
