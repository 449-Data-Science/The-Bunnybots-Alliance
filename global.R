library(shiny)
library(shinycssloaders)
library(shinyWidgets)
library(bslib)

library(tidyverse)
library(DT)
library(ggplot2)

source("R/api-interface.R")
source("R/helper-functions.R")
source("R/table-helpers.R")
source("R/match-details.R")
source("R/api.R")
source("R/api-docs.R")

team_names <- if (file.exists("data/team_names.csv")) {
    readr::read_csv("data/team_names.csv", show_col_types = FALSE)
} else {
    tibble(team = integer(), name = character())
}

POLL_INTERVAL <- 5000
bunny_arena_update <- TRUE
SNAPSHOT_URL <- Sys.getenv("SNAPSHOT_URL")   # set as a secret/env var in Connect Cloud

last_good <- new.env()

or_last_good <- function(key, fn, empty) {
    tryCatch(
        { value <- fn(); assign(key, value, envir = last_good); value },
        error = function(e) {
            message("arena fetch failed [", key, "]: ", conditionMessage(e))
            get0(key, envir = last_good, inherits = FALSE, ifnotfound = empty)
        }
    )
}

read_remote_snapshot <- function() {
    resp <- request(SNAPSHOT_URL) |> req_timeout(5) |> req_perform()
    tmp <- tempfile(); writeBin(resp_body_raw(resp), tmp); readRDS(tmp)
}

# in fetch_arena(), when bunny_arena_update is TRUE:
snap <- or_last_good("snapshot", read_remote_snapshot, NULL)
if (is.null(snap)) return(list(matches = empty_matches(), playoffs = empty_matches(),
                               rankings = tibble(), alliances = tibble()))
snap[c("matches", "playoffs", "rankings", "alliances")]

# reactivePoll checkFunc: a cheap HEAD request; the ETag changes when the file does
checkFunc = function() tryCatch(
    request(SNAPSHOT_URL) |> req_method("HEAD") |> req_timeout(3) |>
        req_perform() |> resp_header("etag"),
    error = function(e) "offline")