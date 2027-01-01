#' Get artist similarity relationships
#'
#' @param artist \code{character} one-element vector with a specified artist
#'
#' @return \code{data.table} object structured as edgelist
#'
#' @examples
#' # Get similarity two levels from given artist
#' edgelist <- get_similar('Closterkeller')
#' level2 <- rbindlist(lapply(
#'   edgelist[, To], get_similar
#' ))
#' edgelist <- rbindlist(list(edgelist, level2))
#'
#' @export
get_similar <- function(artist) {

  if (length(artist) != 1) {
    stop("Supply one artist only")
  }

  edgelist <- fetch(
    build_urls("artist.getsimilar", artist = artist, autocorrect = 0),
    function(parsed_xml) {
      node <- xml_find_first(parsed_xml, "./similarartists")
      entries <- xml_find_all(node, "./artist")
      data.table(
        From = rep(xml_attr(node, "artist"), length(entries)),
        To = child_text(entries, "name"),
        match = as.numeric(child_text(entries, "match"))
      )
    },
    show_progress = FALSE
  )[[1]]
  if (is_failure(edgelist)) {
    stop("last.fm returned no data: ", edgelist$message, call. = FALSE)
  }

  return(edgelist)
}
