# Run the whole analysis, from raw data to the manuscript draft.
# Run from the project root: source("analysis/run.R")

devtools::load_all()

# 1. Download the raw data into data-raw/
download_data(
  url = "https://insileco-workshop.s3.ca-central-1.amazonaws.com/ai-r-workshop/round_goby_occurrences.csv",
  path = "data-raw/occurrences.csv"
)


# 2. Clean the occurrences
occurrences <- clean_occurrences("data-raw/occurrences.csv")


# 3. Analyse
record_summary <- summarize_records(occurrences)
dir.create("outputs", showWarnings = FALSE)
readr::write_csv(record_summary, "outputs/record_summary.csv", na = "")

spread <- summarize_spread(occurrences)
spread_fit <- fit_spread(spread)


# 4. Plot, and save the figure to outputs/
spread_plot <- plot_spread(spread, spread_fit)
ggplot2::ggsave("outputs/spread.png", spread_plot,
                width = 6, height = 4, dpi = 300, bg = "white")


# 5. Render the manuscript draft
