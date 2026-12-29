# Teen Social Media Use and Mental Health

This project explores relationships between social-media use, sleep, age, and
mental-health scores among teenagers. The R analysis compares TikTok, YouTube,
and X (Twitter), and produces descriptive summaries, charts, regression models,
and six hypothesis tests.

## Run the analysis

1. Install R (and optionally RStudio).
2. Put `Social_media_impact_on_life.csv` in the repository's top-level folder.
   The script expects these columns: `Primary_Platform`, `Daily_Usage_Hours`,
   `Sleep_Duration_Hours`, `Mental_Health_Index`, `Age`, and `Gender`.
3. Open `analysis/social_media_analysis.R` in RStudio. Set the working
   directory to the repository's top-level folder, then run the script from
   top to bottom.

The script checks for 4,500 source rows and 2,250 rows across the three
platforms it analyzes. It also calls the course-provided `ulslr()` function in
the T3 test and its diagnostic plot; load that function in your R session
before running the script if it is not already available.

## Project files

- `analysis/social_media_analysis.R` — analysis code and plots.
- [`reports/The_Effect_of_Social_Media_on_Students_Mental_Health.pdf`](reports/The_Effect_of_Social_Media_on_Students_Mental_Health.pdf) —
  the complete findings report.

No dataset has been added yet. Before publishing data, confirm that it may be
shared publicly and does not contain personal or identifying information.
