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

## Before we post the data

- Remove `ProlificID`, `IPAddress`, `LocationLatitude`, `LocationLongitude`, `RecipientEmail`, `RecipientFirstName`, `RecipientLastName`, and `ExternalReference`.
- Read through the conflict descriptions and chat transcripts for names, places, or anything else that could identify someone. Either redact those details or remove the transcript columns and post `per_person_words.csv` instead.
- The script already drops the October 2026 pilot and the survey previews, so it does not matter whether they stay in the file.
