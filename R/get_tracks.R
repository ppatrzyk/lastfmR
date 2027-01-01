#' Get all tracks and their popularity for given artists
#'
#' @param artist one-element \code{character} vector with a specified artist
#'
#' @return \code{data.table} object with columns: track, listeners, scrobbles
#'
#' @examples
#' tracks <- get_tracks(artist = 'Siekiera')
#'
#' @export
get_tracks <- function(artist) {

  tracks <- fetch_pages(
    "artist.gettoptracks", "toptracks",
    function(node) {
      entries <- xml_find_all(node, "./track")
      data.table(
        track = child_text(entries, "name"),
        listeners = as.integer(child_text(entries, "listeners")),
        # not an integer: it can be more than 2^31
        scrobbles = as.numeric(child_text(entries, "playcount"))
      )
    },
    artist = artist, autocorrect = 0,
    # last.fm gives no more than this
    max_entries = 10000
  )

  return(tracks)
}
