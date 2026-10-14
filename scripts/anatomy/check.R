# Offline checks: source function definitions only. No app startup, config,
# private caches, credentials, provider jobs or network requests are loaded.
args <- commandArgs(trailingOnly = TRUE)
root <- if (length(args)) normalizePath(args[1], winslash = "/") else normalizePath(getwd(), winslash = "/")
env <- new.env(parent = baseenv())
sys.source(file.path(root, "R", "store.R"), envir = env)
snapshot <- env$exchange_anatomy_snapshot
now <- 10000
fixture <- function() {
  state <- new.env(parent = emptyenv())
  state$active <- NULL; state$queue <- list(); state$last_attempt <- 9000
  state$global_block <- 0; state$retry_after <- c(latest = 0, symbols = 0, history = 0)
  list(state = state, latest = list(fetched_at = 9400, timestamp = 9300), symbols = list(), interval = 86400)
}
read <- function(f) snapshot(f$latest, f$symbols, f$state, f$interval, now = now)
report <- function(label, ok) { stopifnot(isTRUE(ok)); cat("PASS:", label, "\n") }
f <- fixture();report("idle worker and stale-cache eligibility", read(f)$refresh_reason == "ready" && read(f)$active_type == "idle")
f$latest$fetched_at <- now - 299;report("recent cache gate", read(f)$refresh_reason == "recent_cache")
f$latest$fetched_at <- now - 300;report("exact 300-second boundary", read(f)$refresh_reason == "ready")
f$state$last_attempt <- now - 100;report("recent attempt independent of cache", read(f)$refresh_reason == "recent_attempt")
f$state$global_block <- now + 60;report("finite shared cooldown", read(f)$refresh_reason == "cooldown" && read(f)$cooldown_seconds == 60)
f$state$global_block <- Inf;report("operator cooldown serializes no infinity", read(f)$refresh_reason == "operator_cooldown" && is.null(read(f)$cooldown_seconds))
f <- fixture();f$state$retry_after["latest"] <- now + 90;report("latest-specific cooldown", read(f)$refresh_reason == "cooldown")
f <- fixture();f$state$active <- list(type = "latest");report("active latest cannot duplicate", read(f)$refresh_reason == "latest_pending")
f <- fixture();f$state$queue <- list(list(type = "latest"));report("queued latest cannot duplicate", read(f)$refresh_reason == "latest_pending")
f <- fixture();f$state$queue <- rep(list(list(type = "symbols")), 8);report("waiting-queue capacity", read(f)$refresh_reason == "queue_full")
f <- fixture();f$state$queue <- rep(list(list(type = "history")), 2);f$state$active <- list(type = "history")
report("active history counts toward cap", read(f)$history_jobs == 3 && read(f)$queue_count == 2)
f <- fixture();f$state$queue <- rep(list(list(type = "history")), 7);f$symbols <- NULL
report("reserve room for missing symbols before latest", read(f)$refresh_reason == "queue_full")
f$state$retry_after["symbols"] <- Inf;report("blocked symbol job does not consume an extra slot", read(f)$refresh_reason == "ready")
f <- fixture();f$latest <- NULL;report("missing cache stays unknown", !read(f)$cache_present && is.null(read(f)$cache_age_seconds) && is.null(read(f)$observation_at))
f <- fixture();f$latest$fetched_at <- NA_real_;report("invalid cache timestamp does not fabricate eligibility or age", is.null(read(f)$cache_age_seconds) && read(f)$refresh_reason == "invalid_cache")
f <- fixture();f$state$private <- "DO_NOT_SERIALIZE";f$latest$url <- "DO_NOT_SERIALIZE"
before <- serialize(as.list(f$state), NULL);result <- read(f);after <- serialize(as.list(f$state), NULL)
report("diagnostics never mutate store state", identical(before, after))
report("diagnostics payload excludes raw state and provider objects", !any(grepl("DO_NOT_SERIALIZE", unlist(result))))
for (file in c("app.R", file.path("R", "ui.R"), file.path("R", "store.R"))) invisible(parse(file.path(root, file)))
report("modified R sources parse", TRUE)
cat("Offline snapshot checks complete. Live Shiny/browser checks are separate.\n")
