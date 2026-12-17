# Data

The scripts read these files from this folder.

| File | What it is |
|---|---|
| `agreevpra.csv` | Qualtrics export of the full study (de-identified; see below). Includes the two Qualtrics header rows. |
| `person_level_gemma_scores_anchored_allN.csv` | Gemma 3 27B ratings of praise and agreement, averaged within each participant |
| `turn_level_gemma_scores_anchored_allN.csv` | Gemma 3 27B ratings, one row per chatbot reply (3,577 replies) |
| `factcount_replies_anchored_allN.csv` | Gemma 3 27B count of factual claims, one row per chatbot reply |
| `factcount_person_anchored_allN.csv` | Factual claims per reply, averaged within each participant |
| `per_person_words.csv` | Mean words per participant message. Only needed if the transcript columns are removed from `agreevpra.csv`; `reproduce_all_numbers.R` writes it when they are present. |

## Before these files are posted

- Remove `ProlificID`, `IPAddress`, `LocationLatitude`, `LocationLongitude`, `RecipientEmail`, `RecipientFirstName`, `RecipientLastName`, and `ExternalReference`.
- Read the conflict descriptions and chat transcripts for names, places, or other details that could identify someone. Redact them, or remove the transcript columns and post `per_person_words.csv` instead.
- The pilot (October 2026) and survey previews are removed by the script, so they can stay in the file or be dropped.
