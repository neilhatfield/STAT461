# Data Processing for Andy ----
## Initial data scraping and processing for Andy for 
## Olympic Track Athletes

# Load Packages ----
library(rvest)
library(tidyverse)
library(janitor)

# Load Athlete Id Information ----
## Will need to change once Andy finishing preparing the spreadsheet
andyList <- read.table(
  file = "/Users/njh5464/Desktop/Track Athlete Data.csv",
  header = TRUE,
  sep = ","
)

## Test Cases
# listAth <- c(64593, 86849, 145176, 125954, 106497, 133633, 150470, 75593)

# Scrap Olympedia ----
## Switched to a for loop from lapply in attempt to prevent
## an all connections used error
## Needed to add on a sapply/which pairing to identified failed entries
## Multiple attempts needed to capture athletes

athleteLists5 <- list()

for (i in 1:nrow(andyAttempt5)) {
  athleteLists5[i] <- try(
    expr = {
      read_html(
        x = paste0("https://www.olympedia.org/athletes/", andyList$ID[i])
      ) |>
        html_elements(css = "table") |>
        html_table() |>
        list()
    },
    silent = TRUE
  )

  closeAllConnections()
}

typeList <- sapply(
  X = athleteLists4,
  FUN = class
)

failedIndicies <- which(typeList == "character")

andyAttempt5 <- andyAttempt4[failedIndicies, ]

athleteRecords <- c(
  Filter(function(x) is.list(x), athleteLists),
  Filter(function(x) is.list(x), athleteLists2),
  Filter(function(x) is.list(x), athleteLists3),
  Filter(function(x) is.list(x), athleteLists4),
  Filter(function(x) is.list(x), athleteLists5)
)


# Process Athlete Info ----
athleteRaw <- data.frame()
#length(athleteRecords)
for (i in 1:length(athleteRecords)) {
  athlete <- try(
    athleteRecords[[i]][[1]] |> 
      t() |>
      as.data.frame() |>
      row_to_names(row_number = 1) |>
      clean_names() |>
      filter_out(is.na(full_name))
  )
  
  athleteRaw <- bind_rows(
    athleteRaw,
    athlete
  )
}

athleteData <- athleteRaw |>
  separate_wider_regex(
    cols = measurements,
    patterns = c(height = "\\d+\\scm", "\\s\\/?", weight = "\\s?\\d+-?\\d+?\\skg"),
    too_few = "debug"
  ) |>
  mutate(
    weight = replace_when(
      x = weight,
      is.na(weight) ~ measurements_remainder
    )
  ) |>
  dplyr::select(-measurements_ok, -measurements_matches, -measurements_remainder)

# Process Event Info ----
eventInfo <- data.frame()
for (i in 1:length(athleteRecords)) {
  
  if (athleteRecords[[i]][[2]][1, 1] == "Medals") {
    table <- athleteRecords[[i]][[3]]
  } else {
    table <- athleteRecords[[i]][[2]]
  }
  
  athlete <- table |>
    clean_names() |>
    mutate(
      across(
        .cols = everything(),
        .fns = ~as.character(.x)
      ),
      across(
        .cols = everything(),
        .fns = ~na_if(x = .x, y = c(""))
      )
    ) |>
    fill(games, .direction = "down") |>
    fill(noc_team, .direction = "down") |>
    fill(as, .direction = "down") |>
    filter_out(discipline_sport_event == "Athletics")
  
  eventInfo <- bind_rows(
    eventInfo,
    athlete
  )
}

save(
  athleteData,
  eventInfo,
  file = "~/Desktop/track4Andy.RData"
)
