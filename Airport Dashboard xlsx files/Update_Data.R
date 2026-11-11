# Loading Libraries ----

library(dplyr)
library(sqldf)
library(plotly)
library(eurocontrol)
library(tidyverse)
library(openxlsx)
library(xlsx)
library(glue)
library(readxl)
library(sendmailR)

# Should the data be updated? ----
# Read schedule
schedule <- read_excel(
  "C:/Users/ncashman/EUROCONTROL/ECTL - Performance Review Unit - 08 FACT SHEETS AND DASHBOARD/Update dates/Dates to update dashboard.xlsx",
  sheet = "Sheet1"
)

# Make sure Excel dates are treated as dates
schedule <- schedule %>%
  mutate(date = as.Date(`Dates to update xlsx files`))

today <- Sys.Date()-1

# Check whether script should run today
run_today <- any(
  schedule$date == today,
  na.rm = TRUE
)

if (!run_today) {
  message("Today (", today, ") is not scheduled. Exiting.")
  quit(save = "no", status = 0)
}



log_file <- paste0(
  "C:/Users/ncashman/dev/repos/Airport-dashboard-revamp/Airport Dashboard xlsx files/",
  "Airport_Dashboard_failure",
  ".log")

tryCatch({

  message("Today is scheduled. Starting script...")

  #running script
  source("Airport_Dashboard_data.R")

  message("Script ended successfully.")

}, error = function(e) {

  error_message <- conditionMessage(e)

  log_text <- paste0(
    "Airport Dashboard extraction failed\n",
    "Date and time: ",
    format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    "\n\nError message:\n",
    error_message
  )

  writeLines(log_text, log_file)
  message(log_text)

  #email
  sbj = "Failure: Airport Dashboard xlsx files update"
  msg <- paste0(
    "<p>There was an issue with updating the Airport xlsx files.</p>",
    "<p>Please review the script <b>Airport_dashboard_data.R</b> in the ",
    "<a href='https://github.com/euctrl-pru/Airport-dashboard-revamp'>",
    "Airport-dashboard-revamp repo</a> or contact the DDP team.</p>"
  )

  from <- "nora.cashman@eurocontrol.int"
  to <- c(
      "nora.cashman@eurocontrol.int",
      "dansap@eurocontrol.int"
      NULL
    )

  control <- list(smtpServer = "mailservices.eurocontrol.int")
  email_body <- sendmailR::mime_part(msg)
  email_body[["headers"]][["Content-Type"]] <- "text/html; charset=UTF-8"

  try(
    sendmail(from = from, to = to, subject = sbj, msg = list(email_body), control = control),
    silent = TRUE
  )

  quit(save = "no", status = 1)
})
