# Poker Results Analysis

Analysis of poker session results in R.

## Files

| File | Purpose |
|---|---|
| `data_clean.R` | Loads and cleans the session data |
| `decision_analysis.R` | Decision analysis |
| `session_modeling.R` | Session modelling |
| `poker win analysis.Rproj` | RStudio project file |

## Setup

You need:

- R (RStudio is optional)
- The `dplyr` package, version 1.2.0 or later for `filter_out`: `install.packages("dplyr")`
- A CSV export of your session history, with the columns described under [Data](#data)
- A `.Renviron` file giving the location of that CSV

Copy `.Renviron.example` to `.Renviron` in the project folder and set:

```
POKER_CSV=your_sessions_file.csv
```

Use a filename if the CSV is in the project folder, or a full path if it is elsewhere. The scripts read it with:

```r
raw_data <- read.csv(Sys.getenv("POKER_CSV"))
```

R loads `.Renviron` at startup, so open the project (or start R in the project folder) after creating it, and restart R after any change. If you use a new export, update the filename in `.Renviron`.

`.Renviron` and CSV files are ignored by git, so each user needs to supply their own.

## Data

The CSV has one row per session.

### Timing

| Column | Description |
|---|---|
| `Start Date` | Session start, `MM/DD/YY HH:MM:SS` |
| `End Date` | Session end, same format |
| `Break` | Break time in minutes |

### Session

| Column | Description |
|---|---|
| `Type` | `Cash Game` or `Tournament` |
| `Live` | `1` for live, `0` for online |
| `Tables` | Number of tables played |
| `Hands Count` | Number of hands played (often blank) |
| `Location` | Venue or site |
| `Comment` | Free-text notes |

### Money

| Column | Description |
|---|---|
| `Buyin` | Amount bought in |
| `Cashed Out` | Amount cashed out |
| `Online Net` | Net result recorded for some online sessions |
| `Tips` | Tips paid |
| `Bankroll` | `Live` or `Online` |
| `Currency Code` | `GBP` or `USD` |
| `Currency Rate` | Exchange rate for the session's currency (`1` for GBP) |

### Game

| Column | Description |
|---|---|
| `Limit` | Betting structure, e.g. `No Limit` |
| `Game` | Variant, e.g. `Hold'em`, `Short Deck`, `5 card draw` |
| `Table Size` | Number of seats |
| `Antes` | Ante size (may be blank) |
| `Blinds` | Stakes, e.g. `0.05/0.1` |

### Tournament

These are generally blank for cash games.

| Column | Description |
|---|---|
| `Tournament Type` | `MTT` or `SNG` |
| `Tournament Name` | Name of the tournament |
| `Entry fee` | Cost of entry |
| `Number of players` | Field size |
| `Tournament Features` | E.g. `Bounty`, `Knockout`, `Turbo` |
| `Position` | Finishing position |
