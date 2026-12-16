# Run from the repository root with Rscript benchmarks/large_map_memory.R.
# Compare to the last unblocked implementations on identical inputs.
devtools::load_all(quiet = TRUE)
old <- new.env(parent = asNamespace("OpenSpecy"))
for (file in c("read_ext", "sig_noise", "smooth_intens", "spatial_smooth")) {
  code <- system2("git", c("show", paste0("1c7a92360da2:R/", file, ".R")),
                  stdout = TRUE)
  eval(parse(text = code), envir = old)
}
compare <- function(label, before, after) {
  stopifnot(isTRUE(all.equal(before(), after(), tolerance = 1e-12)))
  elapsed <- function(f) median(replicate(3, system.time(f())[["elapsed"]]))
  baseline <- elapsed(before)
  current <- elapsed(after)
  cat(label, "legacy", baseline, "current", current, "seconds\n")
  if (current > 1.25 * baseline + 0.1) warning(label, " slower than expected")
}
set.seed(73)
y <- matrix(runif(1024 * 4352), 1024)
y[1, seq(1, ncol(y), by = 2)] <- 800
x <- as_OpenSpecy(seq_len(nrow(y)), spectra = y,
                  coords = expand.grid(x = 1:64, y = 1:68))
compare("log total", function() old$.sig_noise_simple_matrix(x, "log_tot_sig"),
        function() OpenSpecy:::.sig_noise_simple_matrix(x, "log_tot_sig"))
compare("SG", function() old$smooth_intens.OpenSpecy(x, window = 51, make_rel = FALSE)$spectra,
        function() smooth_intens(x, window = 51, make_rel = FALSE)$spectra)
compare("spatial", function() old$spatial_smooth(x)$spectra,
        function() spatial_smooth(x)$spectra)

file <- tempfile(fileext = ".h5")
h5 <- hdf5r::H5File$new(file, mode = "w")
info <- h5$create_group("FileInfo")
info[["MetaData"]] <- as.integer(charToRaw(paste0(
  '<VAR NAME="SpectrumPoints">1024</VAR>',
  '<VAR NAME="m_StartFrequency">100</VAR>',
  '<VAR NAME="m_EndFrequency">1123</VAR>'
)))
region <- h5$create_group("Regions")$create_group("Region1")
region[["Dataset"]] <- array(y, c(1024, 64, 68))
h5$close_all()
read_map <- function(reader) {
  map <- reader(file, read_visual = FALSE)
  list(map$wavenumber, map$spectra, map$metadata$file_id)
}
compare("H5", function() read_map(old$read_h5), function() read_map(read_h5))
unlink(file)
