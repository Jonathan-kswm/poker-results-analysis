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

# keep_dates = TRUE leaves Start.Date and End.Date as they are in the raw data
mergeTime <- function(data, keep_dates = FALSE){
  fmt   <- "%m/%d/%y %H:%M:%S"
  start <- as.POSIXct(data$Start.Date, format = fmt, tz = "UTC")
  end   <- as.POSIXct(data$End.Date,   format = fmt, tz = "UTC")

  data <- data %>%
    mutate(Time = as.numeric(difftime(end, start, units = "hours")) - Break / 60) %>%
    select(-Break)

  if (!keep_dates) data <- select(data, -Start.Date, -End.Date)
  data
}

# Replace every Blinds value found in `eqiv` with `target`,
# e.g. eqivblinds(data, eqiv = c("0.1/0.2", "0.1/0.2/0.5"), target = "0.2/0.5")
eqivblinds <- function(data, eqiv = c(), target = "blind"){
  blinds <- as.character(data$Blinds)
  blinds[blinds %in% eqiv] <- target
  data$Blinds <- blinds
  data
}

# Add Profit.BB: Profit divided by the last number after the final slash
# in Blinds (e.g. "0.1/0.2" -> 0.2, "0.1/0.2/0.5" -> 0.5).
profitBB <- function(data){
  bb <- as.numeric(sub("^.*/", "", as.character(data$Blinds)))
  data %>% mutate(Profit.BB = Profit / bb)
}

# Add Buyin.BB and Cashed.Out.BB: Buyin and Cashed.Out divided by the big blind,
# found the same way as in profitBB.
buyinCashOutBB <- function(data){
  bb <- as.numeric(sub("^.*/", "", as.character(data$Blinds)))
  data %>% mutate(Buyin.BB = Buyin / bb,
                  Cashed.Out.BB = Cashed.Out / bb)
}

liveCashClean <- function(data, keep_dates = FALSE){
  # merge the time
  dataM <- mergeTime(data, keep_dates)
  
  # Remove if: Tournament, Live == 0, Bankroll == Online
  dataM %>%
    filter(Type != "Tournament", Live != 0, Bankroll != "Online") %>%
    select(-c(Live,
              Tables,
              Online.Net,
              Tips,
              Hands.Count,
              Limit,
              Game,
              Bankroll,
              Currency.Code,
              Currency.Rate,
              Antes,
              Tournament.Type,
              Tournament.Name,
              Entry.fee,
              Number.of.players,
              Tournament.Features,
              Position,
              Comment)) %>%
    mutate(Profit = Cashed.Out - Buyin)
}

liveTourneyClean <- function(data){
  # TODO: write this as I did with cash but for tourneys
}

allClean <- function(data){
  # TODO: write this so I can see all data across live and online
}

