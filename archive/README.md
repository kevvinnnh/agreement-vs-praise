# Archive

Our first text analysis, kept so the history is clear. It is not used in the paper.

- `gemma_text_ratings.R` rated each chatbot reply with Gemma 3 27B on 0-10 scales we wrote ourselves, and counted factual claims with our own prompt. Neither was checked against human raters.
- `strip_gemma_text.R` removed the reply text from its output files.
- The four CSV files are its ratings, without text.

We replaced it with `analysis/gemma_validated_prompts.R`, which uses prompts that earlier studies validated against human raters.
