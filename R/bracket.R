library(htmltools)
library(dplyr)

# =============================================================================
# Playoffs tab: FRC-style double-elimination bracket (8 alliances)
#
# The tab is added to the navbar once alliance selection data arrives (see
# "Playoffs tab" in app-server.R). Every match box is clickable and opens that
# match on the Matches tab through the same `goto_match` input the results
# tables use (see "BRACKET CLICK-THROUGH" in www/script.js).
# =============================================================================

# ---- Bracket layout ---------------------------------------------------------
# The 2023+ FRC double-elimination bracket, as Cheesy Arena runs it.
# Sources: "A<n>" = alliance seed n, "W<m>" / "L<m>" = winner / loser of M<m>.
# `round` is the column the match is drawn in. Sources always point at an
# earlier row, so the table can be resolved top to bottom.
BRACKET <- tibble::tribble(
    ~label, ~section, ~round, ~red,  ~blue, ~winner_to, ~loser_to,
    "M1",   "upper",  1,      "A1",  "A8",  "M7",       "M5",
    "M2",   "upper",  1,      "A4",  "A5",  "M7",       "M5",
    "M3",   "upper",  1,      "A2",  "A7",  "M8",       "M6",
    "M4",   "upper",  1,      "A3",  "A6",  "M8",       "M6",
    "M5",   "lower",  2,      "L1",  "L2",  "M9",       NA,
    "M6",   "lower",  2,      "L3",  "L4",  "M10",      NA,
    "M7",   "upper",  2,      "W1",  "W2",  "M11",      "M10",
    "M8",   "upper",  2,      "W3",  "W4",  "M11",      "M9",
    "M9",   "lower",  3,      "L8",  "W5",  "M12",      NA,
    "M10",  "lower",  3,      "L7",  "W6",  "M12",      NA,
    "M11",  "upper",  4,      "W7",  "W8",  "Finals",   "M13",
    "M12",  "lower",  4,      "W10", "W9",  "M13",      NA,
    "M13",  "lower",  5,      "L11", "W12", "Finals",   NA
)

FINALS_TO_WIN <- 2   # best of 3

# Upcoming-match colours: 1 = gold, 2 = silver, 3 = bronze (see styles.css)
QUEUE_NAMES <- c("Up next", "On deck", "After that")


# ---- Data helpers -----------------------------------------------------------

# Alliances as a named list, alliance number -> team numbers (character).
# Works with the CSV columns (alliance, captain, ...) and the arena's
# (Alliance, Captain, ...): the first column holds the number, the rest teams.
bracket_alliances <- function(alliances) {
    if (is.null(alliances) || nrow(alliances) == 0) return(list())
    df <- as.data.frame(alliances, stringsAsFactors = FALSE)
    number <- suppressWarnings(as.integer(gsub("\\D", "", df[[1]])))
    out <- list()
    for (i in seq_len(nrow(df))) {
        if (is.na(number[i])) next
        teams <- as.character(unlist(df[i, -1], use.names = FALSE))
        teams <- teams[!is.na(teams) & nzchar(teams) & teams != "0"]
        out[[as.character(number[i])]] <- teams
    }
    out
}

# Which alliance a lineup belongs to: the one sharing the most teams with it.
# (A playoff lineup can be any three of an alliance's teams, in any order.)
alliance_of <- function(teams, alliances) {
    teams <- as.character(teams[!is.na(teams)])
    if (length(teams) == 0 || length(alliances) == 0) return(NA_integer_)
    hits <- vapply(alliances, function(a) sum(teams %in% a), numeric(1))
    if (max(hits) == 0) NA_integer_ else as.integer(names(alliances)[which.max(hits)])
}

# "W7" -> "Winner of M7", for slots the bracket can't fill yet
source_text <- function(src) {
    n <- substring(src, 2)
    switch(substr(src, 1, 1),
           A = paste("Alliance", n),
           W = paste0("Winner of M", n),
           L = paste0("Loser of M", n),
           src)
}


# ---- Bracket state ----------------------------------------------------------
# Everything the tab draws, worked out from the alliances and the raw playoff
# rows (flatten_match() columns). The arena's lineup wins whenever it has one;
# the bracket logic only fills slots the arena hasn't scheduled yet.
bracket_state <- function(alliances_raw, playoffs_raw) {
    alliances <- bracket_alliances(alliances_raw)

    po <- if (is.null(playoffs_raw)) data.frame() else as.data.frame(playoffs_raw)
    need <- c("match_label", "red1", "red2", "red3", "blue1", "blue2", "blue3",
              "red_score", "blue_score")
    for (col in setdiff(need, names(po))) po[[col]] <- rep(NA, nrow(po))
    labels <- as.character(po$match_label)
    done <- !is.na(po$red_score) & !is.na(po$blue_score)

    # The row for a label (the last played one, if a match was replayed)
    row_info <- function(label) {
        idx <- which(labels == label)
        if (length(idx) == 0) return(NULL)
        i <- if (any(done[idx])) max(idx[done[idx]]) else max(idx)
        side <- function(colour) unlist(po[i, paste0(colour, 1:3)], use.names = FALSE)
        list(
            red  = alliance_of(side("red"), alliances),
            blue = alliance_of(side("blue"), alliances),
            red_score = po$red_score[i], blue_score = po$blue_score[i],
            played = done[i]
        )
    }

    final_labels <- labels[grepl("^F[0-9]+$", labels)]
    final_infos  <- lapply(unique(final_labels), row_info)

    # Alliances seen in a match, used to settle a tied score: whoever turns up
    # in the winner's next match won it.
    seen_in <- function(dest) {
        if (dest == "Finals") {
            unlist(lapply(final_infos, function(f) c(f$red, f$blue)))
        } else {
            f <- row_info(dest)
            if (is.null(f)) integer() else c(f$red, f$blue)
        }
    }

    matches <- list()
    resolve <- function(src) {
        n <- substring(src, 2)
        switch(substr(src, 1, 1),
               A = if (length(alliances[[n]])) as.integer(n) else 0L,
               W = matches[[paste0("M", n)]]$winner,
               L = matches[[paste0("M", n)]]$loser)
    }

    for (k in seq_len(nrow(BRACKET))) {
        b <- BRACKET[k, ]
        info <- row_info(b$label)
        red  <- resolve(b$red)
        blue <- resolve(b$blue)
        if (!is.null(info)) {
            if (!is.na(info$red))  red  <- info$red
            if (!is.na(info$blue)) blue <- info$blue
        }
        played <- !is.null(info) && isTRUE(info$played)
        winner <- loser <- NA_integer_
        if (played) {
            if (info$red_score > info$blue_score) {
                winner <- red;  loser <- blue
            } else if (info$blue_score > info$red_score) {
                winner <- blue; loser <- red
            } else {
                w <- intersect(seen_in(b$winner_to), c(red, blue))
                w <- w[!is.na(w)]
                if (length(w) == 1) {
                    winner <- w
                    loser  <- setdiff(c(red, blue), w)[1]
                }
            }
        }
        bye <- is.null(info) && (isTRUE(red == 0) || isTRUE(blue == 0))
        if (bye) {
            winner <- if (isTRUE(red == 0)) blue else red   # NA until that side is known
            loser  <- 0L                                     # the bye carries on down
        }
        matches[[b$label]] <- list(
            label = b$label, section = b$section, round = b$round,
            red = red, blue = blue, red_src = b$red, blue_src = b$blue,
            red_score  = if (played) info$red_score else NA,
            blue_score = if (played) info$blue_score else NA,
            played = played, bye = bye, winner = winner, loser = loser,
            winner_to = b$winner_to, loser_to = b$loser_to
        )
    }

    # ---- Finals: best of three between W11 (red) and W13 (blue) ----
    f_red  <- matches$M11$winner
    f_blue <- matches$M13$winner
    for (f in final_infos) {   # an unsettled tie upstream: trust the arena's lineup
        if (!is.na(f_red) && !is.na(f_blue)) break
        if (is.na(f$red) || is.na(f$blue)) next
        if (is.na(f_red) && is.na(f_blue)) { f_red <- f$red; f_blue <- f$blue }
        else if (is.na(f_red))  f_red  <- setdiff(c(f$red, f$blue), f_blue)[1]
        else                    f_blue <- setdiff(c(f$red, f$blue), f_red)[1]
    }

    game_labels <- unique(c(sprintf("F%d", seq_len(2 * FINALS_TO_WIN - 1)), final_labels))
    game_labels <- game_labels[order(as.integer(substring(game_labels, 2)))]
    wins <- c(red = 0, blue = 0)
    champion_side <- NA_character_
    games <- list()
    for (g in game_labels) {
        info <- row_info(g)
        played <- !is.null(info) && isTRUE(info$played)
        if (!played && !is.na(champion_side)) next   # series already decided
        rs <- bs <- NA
        win_side <- NA_character_
        if (played) {
            rs <- info$red_score; bs <- info$blue_score
            # Score order follows the finals box (W11 first), whatever colour they played
            swapped <- !is.na(info$red) && identical(info$red, f_blue)
            if (swapped) { tmp <- rs; rs <- bs; bs <- tmp }
            if (rs > bs) win_side <- "red" else if (bs > rs) win_side <- "blue"
            if (!is.na(win_side) && is.na(champion_side)) {
                wins[win_side] <- wins[win_side] + 1
                if (wins[win_side] >= FINALS_TO_WIN) champion_side <- win_side
            }
        }
        games[[g]] <- list(label = g, played = played, red_score = rs, blue_score = bs,
                           winner = win_side, if_needed = FALSE)
    }
    # Of the unplayed games, only the first few are certain to be needed
    unplayed <- names(games)[!vapply(games, `[[`, logical(1), "played")]
    still_needed <- max(0, FINALS_TO_WIN - max(wins))
    for (g in unplayed[-seq_len(min(length(unplayed), still_needed))]) games[[g]]$if_needed <- TRUE

    champion <- if (is.na(champion_side)) NA_integer_
                else if (champion_side == "red") f_red else f_blue

    finals <- list(
        red = f_red, blue = f_blue, red_src = "W11", blue_src = "W13",
        wins = wins, games = games, champion = champion,
        started = any(vapply(games, `[[`, logical(1), "played"))
    )

    # ---- Upcoming matches, in schedule order ----
    queue <- list()
    for (m in matches) {
        if (!m$played && !m$bye) queue[[length(queue) + 1]] <- list(
            label = m$label, title = m$label,
            red = m$red, blue = m$blue, red_src = m$red_src, blue_src = m$blue_src
        )
    }
    if (is.na(champion)) for (g in games) {
        if (!g$played) queue[[length(queue) + 1]] <- list(
            label = g$label,
            title = paste0("Finals · ", g$label, if (g$if_needed) " (if needed)"),
            red = f_red, blue = f_blue, red_src = "W11", blue_src = "W13"
        )
    }
    queue <- head(queue, length(QUEUE_NAMES))

    list(alliances = alliances, matches = matches, finals = finals, queue = queue)
}

# Position of a match in the upcoming queue (1 = gold ...), or NA
queue_pos <- function(state, label) {
    hit <- which(vapply(state$queue, `[[`, character(1), "label") %in% label)
    if (length(hit)) min(hit) else NA_integer_
}


# ---- UI pieces --------------------------------------------------------------

# One alliance line in a box: name, its teams underneath, score on the right
bk_side <- function(state, colour, alliance, src, score = NA, outcome = NULL) {
    known <- !is.na(alliance) && alliance != 0
    teams <- if (known) state$alliances[[as.character(alliance)]] else NULL
    div(
        class = paste("bk-side", paste0("bk-", colour), outcome),
        div(
            class = "bk-who",
            span(class = paste("bk-alliance", if (!known) "bk-tbd"),
                 if (known) paste("Alliance", alliance)
                 else if (isTRUE(alliance == 0)) "Bye" else source_text(src)),
            if (known) span(class = "bk-teams",
                            if (length(teams)) paste(teams, collapse = " · ") else "–")
        ),
        if (!is.na(score)) span(class = "bk-score", score)
    )
}

# Attributes that make an element open a match on the Matches tab
goto_attrs <- function(label) {
    list(`data-goto-match` = label, role = "button", tabindex = "0",
         title = paste("Open", label, "on the Matches tab"))
}

bk_badge <- function(pos) {
    if (is.na(pos)) NULL else span(class = "bk-badge", QUEUE_NAMES[pos])
}

bk_match <- function(state, m) {
    pos <- queue_pos(state, m$label)
    outcome <- function(alliance) {
        if (!m$played || is.na(m$winner)) NULL
        else if (identical(alliance, m$winner)) "bk-win" else "bk-lose"
    }
    foot <- paste0(
        "Winner → ", m$winner_to, " · ",
        if (is.na(m$loser_to)) "Loser out" else paste("Loser →", m$loser_to)
    )
    do.call(div, c(
        list(class = paste("bk-match", if (!is.na(pos)) paste0("bk-q", pos),
                           if (m$played) "bk-played")),
        goto_attrs(m$label),
        list(
            div(class = "bk-head", span(class = "bk-label", m$label), bk_badge(pos)),
            bk_side(state, "red",  m$red,  m$red_src,  m$red_score,  outcome(m$red)),
            bk_side(state, "blue", m$blue, m$blue_src, m$blue_score, outcome(m$blue)),
            div(class = "bk-foot", foot)
        )
    ))
}

bk_finals <- function(state) {
    f <- state$finals
    labels <- names(f$games)
    queued <- vapply(labels, function(g) queue_pos(state, g), integer(1))
    pos <- if (all(is.na(queued))) NA_integer_ else min(queued, na.rm = TRUE)

    # The box opens the next final still to play, or else the last one played
    played <- labels[vapply(f$games, `[[`, logical(1), "played")]
    target <- if (!is.na(pos)) labels[which(queued == pos)[1]]
              else if (length(played)) tail(played, 1) else labels[1]

    outcome <- function(colour) {
        if (is.na(f$champion)) NULL
        else if (identical(f[[colour]], f$champion)) "bk-win" else "bk-lose"
    }
    series <- function(colour) if (f$started) f$wins[[colour]] else NA

    chips <- lapply(f$games, function(g) {
        q <- queued[[g$label]]
        score <- if (g$played) {
            tagList(span(class = if (identical(g$winner, "red")) "bk-red-win", g$red_score),
                    "–",
                    span(class = if (identical(g$winner, "blue")) "bk-blue-win", g$blue_score))
        } else if (g$if_needed) "if needed" else "–"
        do.call(div, c(
            list(class = paste("bk-game", if (!is.na(q)) paste0("bk-q", q))),
            goto_attrs(g$label),
            list(span(class = "bk-game-label", g$label), span(class = "bk-game-score", score))
        ))
    })

    do.call(div, c(
        list(class = paste("bk-match bk-finals", if (!is.na(pos)) paste0("bk-q", pos))),
        goto_attrs(target),
        list(
            div(class = "bk-head", span(class = "bk-label", "Finals"),
                span(class = "bk-sub", "Best of 3"), bk_badge(pos)),
            bk_side(state, "red",  f$red,  f$red_src,  series("red"),  outcome("red")),
            bk_side(state, "blue", f$blue, f$blue_src, series("blue"), outcome("blue")),
            div(class = "bk-games", unname(chips)),
            if (!is.na(f$champion)) div(class = "bk-foot bk-champ-note",
                                        icon("trophy"), paste(" Alliance", f$champion, "wins the event"))
            else div(class = "bk-foot", "First to 2 wins")
        )
    ))
}

# Gold / silver / bronze cards above the bracket
bk_next_card <- function(state, item, pos) {
    do.call(div, c(
        list(class = paste("bk-next", paste0("bk-q", pos))),
        goto_attrs(item$label),
        list(
            div(class = "bk-head", span(class = "bk-badge", QUEUE_NAMES[pos]),
                span(class = "bk-label", item$title)),
            div(class = "bk-next-body",
                bk_side(state, "red",  item$red,  item$red_src),
                span(class = "bk-vs", "vs"),
                bk_side(state, "blue", item$blue, item$blue_src))
        )
    ))
}

# Grid placement helper: a column of boxes at a given row / column
bk_cell <- function(row, col, ...) {
    div(class = "bk-cell", style = sprintf("grid-row: %s; grid-column: %s;", row, col), ...)
}

playoff_bracket_ui <- function(state) {
    m <- state$matches
    boxes <- function(section, round) {
        hits <- Filter(function(x) x$section == section && x$round == round, m)
        lapply(hits, function(x) bk_match(state, x))
    }
    round_names <- c("Round 1", "Round 2", "Round 3", "Round 4", "Round 5", "Finals")

    grid <- div(
        class = "bk-grid",
        lapply(seq_along(round_names), function(i) {
            div(class = "bk-col-head", style = sprintf("grid-row: 1; grid-column: %d;", i),
                round_names[i])
        }),
        div(class = "bk-section-label", style = "grid-row: 2; grid-column: 1 / 6;", "Upper bracket"),
        lapply(1:5, function(r) bk_cell(3, r, boxes("upper", r))),
        div(class = "bk-section-label", style = "grid-row: 4; grid-column: 1 / 6;", "Lower bracket"),
        lapply(2:5, function(r) bk_cell(5, r, boxes("lower", r))),
        bk_cell("2 / 6", 6, bk_finals(state))
    )

    champ <- state$finals$champion
    top <- if (!is.na(champ)) {
        teams <- state$alliances[[as.character(champ)]]
        div(class = "card bk-champion",
            icon("trophy"),
            div(span(class = "bk-champion-title", paste("Alliance", champ, "· Event Champions")),
                span(class = "bk-champion-teams", paste(teams, collapse = " · "))))
    } else if (length(state$queue)) {
        card(
            fill = FALSE,
            card_header("Up Next"),
            card_body(fillable = FALSE, div(
                class = "bk-next-row",
                lapply(seq_along(state$queue), function(i) bk_next_card(state, state$queue[[i]], i))
            ))
        )
    }

    tagList(
        top,
        card(
            fill = FALSE,
            class = "bracket-card",
            card_header("Playoff Bracket"),
            card_body(
                fillable = FALSE,
                p(class = "download-note bk-hint",
                  span(class = "bk-swipe", " Swipe sideways to see the whole bracket.")),
                div(class = "bk-scroll", grid)
            )
        )
    )
}

# The tab itself; app-server.R inserts it after Results once alliances exist
playoffs_tab <- function() {
    nav_panel(title = "Playoffs", value = "Playoffs", uiOutput("playoff_bracket"))
}
