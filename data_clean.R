library(dplyr)

raw_data <- read.csv("sessions_26_12_07-04_30_27.csv")

# remove online games
# change start and end date to hours
# add a net profit session
# remove tournaments

# create four tables of all data, psoc, home game, casino

reduced_data <- filter_out(raw_data, .by = c("Tournament", "Online"))
