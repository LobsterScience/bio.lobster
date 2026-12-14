#' @export

save_ggplot <- function(filename, plot = ggplot2::last_plot(), ...) {
  ggplot2::ggsave(filename, plot = plot, ...)
  dat <- list(
    main = plot$data,
    layers = lapply(plot$layers, function(x) x$data)
  )
  datafile <- paste0(tools::file_path_sans_ext(filename), "_data.rds")
  saveRDS(dat, datafile)
}