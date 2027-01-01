#' Get info about artists
#'
#' @param artist_vector \code{character} vector with specified artists
#'
#' @return \code{data.table} object with columns: artist, artist_tag, global_listeners, global_scrobbles
#'
#' @examples
#' artists <- c("Anthrax", "Metallica", "Megadeth", "Slayer")
#' artist_info <- get_artist_info(artist_vector = artists)
#'
#' @seealso \code{\link{get_library_info}}
#'
#' @export
get_artist_info <- function(artist_vector){

  results <- fetch(
    build_urls("artist.getInfo", artist = artist_vector, autocorrect = 0),
    function(parsed_xml) {
      data.table(
        global_listeners = as.integer(xml_text(xml_find_first(parsed_xml, "./artist/stats/listeners"))),
        # not an integer: the most popular artists have more than 2^31 scrobbles
        global_scrobbles = as.numeric(xml_text(xml_find_first(parsed_xml, "./artist/stats/playcount"))),
        artist_tags = paste(xml_text(xml_find_all(parsed_xml, "./artist/tags/tag/name")), collapse = "; ")
      )
    }
  )

  failed <- vapply(results, is_failure, logical(1))
  for (i in which(failed)) {
    warning(sprintf(
      "NA values returned for artist %s: %s", artist_vector[i], results[[i]]$message
    ), call. = FALSE)
  }
  results[failed] <- list(data.table(
    global_listeners = NA_integer_, global_scrobbles = NA_real_, artist_tags = NA_character_
  ))

  return(data.table(artist = artist_vector, rbindlist(results)))
}
