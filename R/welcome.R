library(htmltools)
library(bslib)

# =============================================================================
# Welcome card on the Results tab.
#
# Until alliance selection begins, the Alliances and Playoff Results cards have
# nothing to show, so this card takes their place (see output$results_side in
# app-server.R). Edit the wording here.
# =============================================================================

FEEDBACK_EMAIL <- "449datascience@gmail.com"

# TRUE when a table has no rows, or none of its team columns are filled in yet
# (the arena can list alliances or playoff slots before any teams are placed).
no_teams_yet <- function(df, team_cols) {
    if (is.null(df) || nrow(df) == 0) return(TRUE)
    names(df) <- tolower(gsub("[^A-Za-z0-9]+", "_", names(df)))
    cols <- intersect(team_cols, names(df))
    length(cols) > 0 && all(is.na(as.matrix(df[cols])))
}

# Show the welcome card only while BOTH the alliances and the playoffs are empty.
# Works with the CSV columns (captain, first_pick) and the arena's (Captain, First Pick).
results_are_empty <- function(alliances, playoffs) {
    no_teams_yet(alliances, c("captain", "first_pick", "second_pick")) &&
        no_teams_yet(playoffs, c("red1", "red2", "red3", "blue1", "blue2", "blue3"))
}

welcome_card <- function() {
    badge <- function(letter) span(class = "rp on", letter)

    card(
        class = "welcome-card",
        card_header("Welcome to The Bunnybots Alliance!"),
        fill = FALSE,
        card_body(
            fillable = FALSE,
            p(
                class = "welcome-lead",
                "The Bunnybots Alliance (TBA) is your home for every score, ranking and stat from ",
                "Bunnybots 2026: Harvest Havoc. Just like The Blue Alliance ",
                "during the regular season, it's here to help you follow the action ",
                "from the stands or pull data for your scouting."
            ),

            h4("Getting around"),
            tags$ul(
                tags$li(strong("Click a team number"), " anywhere on the site to see all of ",
                        "that team's matches on the ", strong("Teams"), " tab."),
                tags$li(strong("Click a match number"), " in the results tables to open it on the ",
                        strong("Matches"), " tab, with a field view and a full score breakdown."),
                tags$li("Use the ", strong("Search"), " box above a table to filter it by team, ",
                        "match, or anything else in it."),
                #tags$li("Click the title bar at any time to come back to this page.")
            ),

            h4("Reading the results"),
            tags$ul(
                tags$li("The winning score in each match is shown in bold; matches that ",
                        "haven't been played yet are greyed out."),
                tags$li(
                    "The small badges next to each score are the bonus ranking points, ",
                    "filled in when the alliance earned them:",
                    div(class = "rp-legend",
                        badge("S"), "Stocked", badge("B"), "Baked", badge("D"), "Dinner")
                ),
                if (isTRUE(bunny_arena_update)) {
                    tags$li("Results, rankings and stats update on their own as matches ",
                            "are scored, so there's no need to refresh.")
                }
            ),

            h4("For scouts and data scientists"),
            tags$ul(
                tags$li("The ", strong("Insights"), " tab estimates each team's contribution ",
                        "(OPR) to the score and to every scoring element."),
                tags$li("The ", strong("Scouting"), " tab has CSV downloads of everything ",
                        "here, plus a free, read-only API you can plug into your own ",
                        "scouting sheets and apps.")
            ),

            div(
                class = "welcome-note",
                strong("Alliance selection is coming! "),
                "Alliances and playoff results will take over this spot as soon as it begins."
            ),

            p(
                class = "welcome-feedback",
                "Have an idea or spotted something off? Email us at ",
                a(FEEDBACK_EMAIL, href = paste0("mailto:", FEEDBACK_EMAIL)),
                ". Good luck, and happy harvesting!"
            )
        )
    )
}
