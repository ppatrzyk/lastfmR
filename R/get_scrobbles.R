#' Get all scroblles for a given user
#'
#' @param user Last.fm username
#' @param timezone (optional) defaults to GMT.
#' Pass any timezone name as in \code{OlsonNames()} if you need to convert
#'
#' @return \code{data.table} object with columns: date, track, artist, album
#'
#' @examples
#' scrobbles <- get_scrobbles(user = "enter_your_username")
#'
#' @export
get_scrobbles <- function(user, timezone = 'GMT') {

  scrobbles <- fetch_pages(
    "user.getRecentTracks", "recenttracks",
    function(node) {
      # every page starts with the track that the user is playing right now, if any
      entries <- xml_find_all(node, "./track[not(@nowplaying)]")
      data.table(
        date = as.numeric(xml_attr(xml_find_first(entries, "./date"), "uts")),
        artist = child_text(entries, "artist"),
        track = child_text(entries, "name"),
        album = child_text(entries, "album")
      )
    },
    user = user
  )

  #handle missing values
  #assumes anything before 2000-01-01 to be error
  scrobbles$date[which(scrobbles$date < 946684800)] <- NA
  scrobbles$album[grepl("^\\s*$", scrobbles$album)] <- NA

  #last.fm returns GMT
  scrobbles$date <- as.POSIXct(scrobbles$date, origin = "1970-01-01", tz = timezone)

  return(scrobbles)
}
