#' Get all tags and their frequency for given artists
#'
#' @param artist_vector \code{character} vector with specified artists
#'
#' @return \code{data.table} object with columns: artist, tag, tag_freq
#'
#' @examples
#' tags <- get_tags(artist_vector = c('Saxon', 'Iron Maiden'))
#'
#' @export
get_tags <- function(artist_vector) {

  results <- fetch(
    build_urls("artist.gettoptags", artist = artist_vector, autocorrect = 0),
    function(parsed_xml) {
      entries <- xml_find_all(parsed_xml, "./toptags/tag")
      data.table(
        tag = child_text(entries, "name"),
        tag_freq = as.integer(child_text(entries, "count"))
      )
    }
  )

  tags <- lapply(seq_along(results), function(i) {
    if (is_failure(results[[i]])) {
      warning(sprintf("No tags for artist %s: %s", artist_vector[i], results[[i]]$message), call. = FALSE)
      return(NULL)
    }
    if (nrow(results[[i]]) == 0) {
      warning(sprintf("Artist %s has no tags", artist_vector[i]), call. = FALSE)
    }
    data.table(artist = rep(artist_vector[i], nrow(results[[i]])), results[[i]])
  })

  return(rbindlist(tags))
}
