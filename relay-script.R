source("R/api-interface.R")   # get_matches(), get_rankings(), get_alliances()
library(aws.s3)               # or paws; credentials come from env vars

last_hash <- ""
repeat {
    snap <- tryCatch(list(
        matches   = get_matches("qualification"),
        playoffs  = get_matches("playoff"),
        rankings  = get_rankings(),
        alliances = get_alliances(),
        updated   = Sys.time()
    ), error = function(e) { message("arena read failed: ", conditionMessage(e)); NULL })
    
    if (!is.null(snap)) {
        h <- rlang::hash(snap[1:4])
        if (h != last_hash) {                       # only upload when something changed
            f <- tempfile(fileext = ".rds"); saveRDS(snap, f)
            ok <- tryCatch(
                put_object(f, object = "snapshot.rds", bucket = "team449-bunnybots-2026",
                           headers = list(`Cache-Control` = "no-cache")),
                error = function(e) FALSE)
            if (isTRUE(ok)) {
                last_hash <- h
                message(format(Sys.time(), "%H:%M:%S"), " uploaded snapshot")
            }
        }
    }
    Sys.sleep(5)
}
