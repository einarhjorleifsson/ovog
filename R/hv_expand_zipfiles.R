#' Unpack zip files that hold other zip files
#'
#' A cruise folder is often zipped whole, giving a zip of hafvog's station zips.
#' Any zip whose entries include zip files is unpacked into a temporary folder
#' and replaced by the zips it holds (recursively); other zips are returned as
#' they are. The original files are not changed.
#'
#' @param zipfiles File names, including path
#'
#' @return A character vector of zip files that hold hafvog's json files
#' @export
hv_expand_zipfiles <- function(zipfiles) {
  zipfiles |>
    purrr::map(function(z) {
      if (!file.exists(z)) stop(paste0("File ", z, " does not exist"))
      inner <- utils::unzip(z, list = TRUE) |> dplyr::pull(Name)
      inner <- inner[grepl("\\.zip$", inner, ignore.case = TRUE)]
      if (length(inner) == 0) return(z)
      exdir <- tempfile("hv_")
      utils::unzip(z, files = inner, exdir = exdir)
      hv_expand_zipfiles(file.path(exdir, inner))
    }) |>
    unlist()
}
