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
source("R/field-art.R")

team_names <- if (file.exists("data/team_names.csv")) {
    readr::read_csv("data/team_names.csv", show_col_types = FALSE)
} else {
    tibble(team = integer(), name = character())
}

POLL_INTERVAL <- 5000
bunny_arena_update <- FALSE
#cheesy_base_url <- Sys.getenv("ARENA_URL", "http://10.0.100.5:8080")
cheesy_base_url <- Sys.getenv("ARENA_URL", "http://localhost:8080")
SNAPSHOT_URL <- Sys.getenv("SNAPSHOT_URL")

# =============================================================================
# Arena data
#
# The arena stays on the venue's private network. relay-script.R, running on a
# laptop plugged into that network, uploads a snapshot (snapshot.rds) to S3
# whenever something changes. Everything here reads that snapshot instead of
# the arena itself.
# =============================================================================

last_good <- new.env()

# Run fn(); on failure, return the last value that worked (or `empty`)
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
    tmp <- tempfile(fileext = ".rds")
    on.exit(unlink(tmp))
    writeBin(resp_body_raw(resp), tmp)
    readRDS(tmp)
}

empty_arena <- function() {
    list(matches = empty_matches(), playoffs = empty_matches(),
         rankings = tibble(), alliances = tibble())
}

# All four tables at once. Used by arena() below and by the public API (R/api.R).
fetch_arena <- function() {
    if (!bunny_arena_update) {
        return(list(
            matches   = read_csv("data/matches.csv",   show_col_types = FALSE),
            playoffs  = read_csv("data/playoffs.csv",  show_col_types = FALSE),
            rankings  = read_csv("data/rankings.csv",  show_col_types = FALSE),
            alliances = read_csv("data/alliances.csv", show_col_types = FALSE)
        ))
    }
    snap <- or_last_good("snapshot", read_remote_snapshot, NULL)
    if (is.null(snap)) return(empty_arena())
    snap[c("matches", "playoffs", "rankings", "alliances")]
}

# Cheap change check: a HEAD request whose ETag changes whenever the relay
# uploads a new snapshot. While offline it returns the same value, so the app
# keeps showing the last good data instead of refetching.
snapshot_version <- function() {
    tryCatch(
        request(SNAPSHOT_URL) |> req_method("HEAD") |> req_timeout(3) |>
            req_perform() |> resp_header("etag"),
        error = function(e) "offline"
    )
}

# Shared by every session: one fetch per new snapshot, not one per viewer
arena <- reactivePoll(
    POLL_INTERVAL, session = NULL,
    checkFunc = snapshot_version,
    valueFunc = fetch_arena
)