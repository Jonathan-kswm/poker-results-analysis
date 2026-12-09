library(dplyr)

# Re-read .Renviron so edits take effect without restarting R
if (file.exists(".Renviron")) readRenviron(".Renviron")

csv_path <- Sys.getenv("POKER_CSV")
if (csv_path == "") {
  stop("POKER_CSV is not set. Add `POKER_CSV=your_file.csv` to .Renviron (see .Renviron.example).")
}
if (!file.exists(csv_path)) {
  stop("CSV file not found: ", csv_path)
}

raw_data <- read.csv(csv_path)

# remove online games
# change start and end date to hours
# add a net profit session
# remove tournaments

# create four tables of all data, psoc, home game, casino

# Why dont we create functions now for the data clean

_mergeTime <- function(){}

liveCashClean <- function(){}

liveTourneyClean <- function(){}

allClean <- function(){}

