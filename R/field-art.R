# =============================================================================
# Field View drawn with the SVG art in www/field/
#
# Swap any picture by replacing its file (same name, same artboard size) and
# redeploying. If a file is missing, the old drawn graphic is shown instead.
# Uses helpers from match-details.R.
# =============================================================================

FIELD_ART <- c(
    pantry_red  = "red-shelf.svg",    pantry_blue = "blue-shelf.svg",
    oven_red    = "oven-red.svg",     oven_blue   = "blue-oven.svg",
    picnic_red  = "red-picnic.svg",   picnic_blue = "blue-picnic.svg",
    carrot      = "shelf-carrot.svg", cake        = "shelf-carrot-cake.svg"
)

# The drawn part of each artboard (x, y, width, height), which trims the blank
# margins. If you move or resize art on its artboard, update these.
ART_CROP <- list(
    pantry = c(36, 28, 418, 512),
    oven   = c(52, 46, 450, 472),
    picnic = c(750, 890, 1178, 1018),
    carrot = c(182, 670, 197, 111),
    cake   = c(201, 401, 164, 123)
)

# Full artboard size (width, height) of each kind of file
ART_BOARD <- list(
    pantry = c(450, 556),         oven   = c(522, 550),
    picnic = c(2458.25, 2500.51),
    carrot = c(1358.29, 1321.41), cake   = c(1358.29, 1321.41)
)

# Layer names inside the picnic files, for Robot 1 / 2 / 3
BUNNY_LAYERS <- c("Layer_12", "Layer_12_copy", "Layer_12_copy_2")

art_path  <- function(key) file.path("www", "field", FIELD_ART[[key]])
art_ready <- function() all(file.exists(vapply(names(FIELD_ART), art_path, "")))

# The ?v= tag stops browsers from showing an old picture after you replace it
art_url <- function(key) {
    paste0("field/", FIELD_ART[[key]], "?v=", as.integer(file.mtime(art_path(key))))
}

# Place a piece of art, cropped, with its top-left at (x, y), `width` units wide.
# `href` is wrapped in its own <image>, so each file keeps its own CSS classes.
art_image <- function(href, type, x, y, width, class = "") {
    crop <- ART_CROP[[type]]
    full <- ART_BOARD[[type]]
    sprintf(
        '<svg class="%s" x="%.1f" y="%.1f" width="%.1f" height="%.1f" viewBox="%g %g %g %g"><image href="%s" width="%g" height="%g"/></svg>',
        class, x, y, width, width * crop[4] / crop[3],
        crop[1], crop[2], crop[3], crop[4], href, full[1], full[2])
}

# Split a picnic file into the blanket and one picture per bunny, so a bunny
# can be faded on its own. Cached until the file changes.
art_cache <- new.env()

picnic_layers <- function(key) {
    path <- art_path(key)
    id <- paste(key, as.numeric(file.mtime(path)))
    if (!is.null(art_cache[[id]])) return(art_cache[[id]])
    
    data_uri <- function(doc) {
        paste0("data:image/svg+xml;base64,",
               jsonlite::base64_enc(charToRaw(enc2utf8(as.character(doc)))))
    }
    groups <- function(doc) xml2::xml_find_all(doc, "/*/*[local-name()='g']")
    
    base <- xml2::read_xml(path)
    all_groups <- groups(base)
    found <- all(BUNNY_LAYERS %in% xml2::xml_attr(all_groups, "id"))
    
    out <- if (!found) {
        # Layers were renamed: show the whole picture, without fading
        list(base = art_url(key), bunnies = NULL)
    } else {
        bunnies <- vapply(BUNNY_LAYERS, function(layer) {
            doc <- xml2::read_xml(path)
            g <- groups(doc)
            xml2::xml_remove(g[!xml2::xml_attr(g, "id") %in% layer])
            data_uri(doc)
        }, "")
        xml2::xml_remove(all_groups[xml2::xml_attr(all_groups, "id") %in% BUNNY_LAYERS])
        list(base = data_uri(base), bunnies = unname(bunnies))
    }
    assign(id, out, envir = art_cache)
    out
}

# A carrot (1) or cake (2) centred on cx, sitting with its bottom at `bottom`
art_item <- function(kind, cx, bottom, width) {
    type <- if (kind == 2) "cake" else "carrot"
    crop <- ART_CROP[[type]]
    art_image(art_url(type), type, cx - width / 2,
              bottom - width * crop[4] / crop[3], width)
}

num0 <- function(x) {
    v <- suppressWarnings(as.integer(x))
    if (length(v) == 0 || is.na(v[1])) 0L else v[1]
}

# Cabinet with three shelves (L3 on top). The treats are big and overlap.
art_pantry <- function(row, side, cx, y0, width = 360) {
    crop <- ART_CROP$pantry
    k <- width / crop[3]
    x0 <- cx - width / 2
    # artboard coordinates -> graphic coordinates
    gx <- function(x) x0 + (x - crop[1]) * k
    gy <- function(y) y0 + (y - crop[2]) * k
    
    out <- art_image(art_url(paste0("pantry_", side)), "pantry", x0, y0, width)
    shelf_bottom <- c(193, 348, 492)           # where items sit: L3, L2, L1
    for (s in 1:3) {
        slots <- shelf_slots(row, 4 - s, side)
        for (j in rev(seq_along(slots))) {      # right to left: left ends up on top
            if (slots[j] == 0) next             # empty slot: bare cloth
            out <- paste0(out, art_item(
                slots[j], gx(239 + (j - (PANTRY_SLOTS + 1) / 2) * 53), gy(shelf_bottom[s]),
                (if (slots[j] == 2) 84 else 93) * k))
        }
    }
    out
}

# Cake on the top rack, carrot on the bottom one, each with its count level
# with it on the right. The screen shows the oven points.
art_oven <- function(row, side, cx, y0, width = 270) {
    crop <- ART_CROP$oven
    k <- width / crop[3]
    x0 <- cx - width / 2
    gx <- function(x) x0 + (x - crop[1]) * k
    gy <- function(y) y0 + (y - crop[2]) * k
    
    cakes   <- num0(row[[paste0("cake_oven_", side)]])
    carrots <- num0(row[[paste0("carrot_oven_", side)]])
    points  <- cakes * SCORING$cake[["oven"]] + carrots * SCORING$carrot[["oven"]]
    
    # a treat centred on artboard height `mid`, with its count centred beside it
    rack <- function(kind, mid, item_width, count) {
        item <- ART_CROP[[if (kind == 2) "cake" else "carrot"]]
        paste0(
            art_item(kind, gx(210), gy(mid + item_width * item[4] / item[3] / 2), item_width * k),
            # 14 is about half the height of the 40px digits
            svg_text(gx(365), gy(mid) + 14, paste0("\u00d7", count), "mg-rack"))
    }
    
    paste0(
        art_image(art_url(paste0("oven_", side)), "oven", x0, y0, width),
        sprintf('<g><title>Oven points</title>%s</g>',
                svg_text(gx(274), gy(161) + 9, paste0("+", points), "mg-screen")),
        rack(2, 298, 126, cakes),
        rack(1, 402, 130, carrots)
    )
}

# What one robot hauled, on its plate (centre px, py)
art_plate <- function(items, px, py, k, angle) {
    if (length(items) == 0) return("")
    out <- ""
    if (length(items) <= 4) {
        cols <- min(length(items), 2)
        rows <- ceiling(length(items) / 2)
        for (n in seq_along(items)) {
            col <- (n - 1) %% 2
            rw  <- (n - 1) %/% 2
            out <- paste0(out, art_item(
                items[n],
                px + (col - (cols - 1) / 2) * 130 * k,
                py + ((rw - (rows - 1) / 2) * 88 + 40) * k,
                (if (items[n] == 2) 105 else 122) * k))
        }
    } else {
        # Too many to draw one by one: an icon and a count for each kind
        kinds <- sort(unique(items))
        for (n in seq_along(kinds)) {
            y <- py + ((n - 1 - (length(kinds) - 1) / 2) * 88 + 40) * k
            out <- paste0(
                out,
                art_item(kinds[n], px - 60 * k, y, (if (kinds[n] == 2) 100 else 118) * k),
                svg_text(px + 15 * k, y - 8 * k, paste0("×", sum(items == kinds[n])),
                         "mg-plate", "start"))
        }
    }
    sprintf('<g transform="rotate(%.1f %.1f %.1f)">%s</g>', angle, px, py, out)
}

# Picnic blanket: one bunny and one plate per robot
art_endgame <- function(row, side, cx, y0, width = 380) {
    crop <- ART_CROP$picnic
    k <- width / crop[3]
    x0 <- cx - width / 2
    gx <- function(x) x0 + (x - crop[1]) * k
    gy <- function(y) y0 + (y - crop[2]) * k
    
    s <- if (side == "red") "R" else "B"
    layers <- picnic_layers(paste0("picnic_", side))
    
    plate_x <- c(1042, 1346, 1649); plate_y <- c(1043, 1342, 1043); tilt <- c(8.9, 0, -8.9)
    tag_x   <- c(897, 1330, 1783);  tag_y   <- c(1632, 1942, 1620)   # a little below each bunny
    
    out <- art_image(layers$base, "picnic", x0, y0, width)
    robots <- ""
    for (i in 1:3) {
        team <- row[[paste0(side, i)]]
        team <- if (is.na(team)) "–" else as.character(team)
        parked <- isTRUE(as.logical(row[[paste0("park_", s, i)]]))
        faded <- if (parked) "" else "mg-away"
        
        bunny <- if (is.null(layers$bunnies)) "" else
            art_image(layers$bunnies[i], "picnic", x0, y0, width, faded)
        tag <- paste0(
            sprintf('<rect class="%s" x="%.1f" y="%.1f" width="104" height="28" rx="14"/>',
                    if (parked) paste0("mg-", side) else "mg-off", gx(tag_x[i]) - 52, gy(tag_y[i])),
            svg_text(gx(tag_x[i]), gy(tag_y[i]) + 20, paste0(s, i, " · ", team),
                     if (parked) "mg-tag" else "mg-tag mg-team-off"))
        
        robots <- paste0(
            robots,
            sprintf('<g><title>%s</title>',
                    htmlEscape(paste0("Team ", team, if (parked) " (parked)" else " (not parked)"))),
            bunny,
            sprintf('<g class="%s">%s</g>', faded,
                    art_plate(haul_items(row, side, i), gx(plate_x[i]), gy(plate_y[i]), k, tilt[i])),
            tag,
            '</g>')
    }
    paste0(out, robots)
}

# Kept here so styles.css doesn't need to change
FIELD_ART_CSS <- "
.match-graphic .mg-away { opacity: 0.3; filter: grayscale(1); }
.match-graphic .mg-screen { font-size: 25px; font-weight: 700; }
.match-graphic .mg-rack, .match-graphic .mg-plate {
    font-weight: 700; paint-order: stroke; stroke: #fff8ec; stroke-width: 4px; stroke-linejoin: round;
}
.match-graphic .mg-rack { font-size: 40px; }
.match-graphic .mg-plate { font-size: 18px; }
.match-graphic .mg-tag { font-size: 18px; font-weight: 700; fill: #fff; }
.match-graphic .mg-tag.mg-team-off { fill: var(--ink); }
"

field_art_graphic <- function(row) {
    if (!art_ready()) return(match_graphic(row))
    
    right <- if (GRAPHIC_LEFT == "blue") "red" else "blue"
    sides <- c(GRAPHIC_LEFT, right)
    centre <- c(222, 661)
    
    out <- paste0(
        svg_text(10, 62, "PANTRY", "mg-section", "start"),
        svg_text(10, 548, "OVEN", "mg-section", "start"),
        svg_text(10, 874, "ENDGAME", "mg-section", "start")
    )
    for (k in 1:2) {
        side <- sides[k]
        score <- row[[paste0(side, "_score")]]
        caption <- paste0(tools::toTitleCase(side),
                          if (!is.na(score)) paste0(" · ", score))
        out <- paste0(
            out,
            svg_text(centre[k], 30, caption, paste0("mg-caption mg-caption-", side)),
            art_pantry(row, side, centre[k], 76),
            art_oven(row, side, centre[k], 556),
            art_endgame(row, side, centre[k], 886)
        )
    }
    
    icon <- function(type) {
        crop <- ART_CROP[[type]]
        sprintf('<svg width="26" height="%.0f" viewBox="%g %g %g %g"><image href="%s" width="1358.29" height="1321.41"/></svg>',
                26 * crop[4] / crop[3], crop[1], crop[2], crop[3], crop[4], art_url(type))
    }
    
    HTML(paste0(
        '<style>', FIELD_ART_CSS, '</style>',
        '<svg class="match-graphic" viewBox="0 0 884 1264" role="img" ',
        'aria-label="Field graphic: pantry shelves, ovens and picnic robots for each alliance" ',
        'xmlns="http://www.w3.org/2000/svg">', out, '</svg>',
        '<div class="mg-legend">',
        '<span>', icon("carrot"), ' Carrot</span>',
        '<span>', icon("cake"), ' Carrot cake</span>',
        '<span>Faded bunny = not parked</span>',
        '</div>',
        '<div class="mg-credit">', 
        '<span>', 'Human Art :D</span>',
        '<span>', 'Credit: Victoria Regachuelo</span>',
        '</div>'
    ))
}
