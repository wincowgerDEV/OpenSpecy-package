# Run from the repository root with Rscript benchmarks/shiny_heatmap.R
devtools::load_all(quiet = TRUE)
source("inst/shiny/global.R")
md <- expand.grid(x = seq_len(416), y = seq_len(354))
values <- seq_len(nrow(md))
reject <- values %% 7L == 0L
reason <- ifelse(reject, "signal/noise", NA_character_)
legacy <- function() {
  grid <- function(x) OpenSpecy:::.particle_map_grid(md, x, 1, c(0, 0))$z
  codes <- grid(match(reason, "signal/noise"))
  list(z = grid(values), rejected = grid(ifelse(reject, 1, NA_real_)),
       rejection_reason = ifelse(is.na(codes), NA_character_, "signal/noise"))
}
current <- function() {
  data <- app_ordinary_heatmap_data(md, values, FALSE, "Signal", reject, reason)
  data[c("z", "rejected", "rejection_reason")]
}
stopifnot(identical(legacy(), current()))
elapsed <- function(f) median(replicate(7, system.time(f())[["elapsed"]]))
times <- c(previous = elapsed(legacy), current = elapsed(current))
print(times)
if(times[[2L]] > times[[1L]] * 1.2 + 0.01) stop("Heatmap gridding regression")
