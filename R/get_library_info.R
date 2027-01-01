#' Get info about all artists from a user's library
#'
#' @param user Last.fm username
#'
#' @param user_scrobbles_only defaults to \code{FALSE}. Set to \code{TRUE}
#' if you only need user scrobbles (function return faster)
#'
#' @return \code{data.table} object with columns: artist, artist_tag, global_listners, global_scrobbles
#'
#' @examples
#' artist_info <- get_library_info(user = "enter_your_username")
#'
#' @seealso \code{\link{get_library_info}}
#'
#' @export
get_library_info <- function(user, user_scrobbles_only = FALSE){

  user_artists <- fetch_pages(
    "library.getartists", "artists",
    function(node) {
      entries <- xml_find_all(node, "./artist")
      data.table(
        artist = child_text(entries, "name"),
        user_scrobbles = as.integer(child_text(entries, "playcount"))
      )
    },
    user = user
  )

  if(user_scrobbles_only || nrow(user_artists) == 0){
    return(user_artists)
  }

  # one row per artist, in the same order as user_artists
  artist_info <- get_artist_info(artist_vector = user_artists$artist)
  artist_info$artist <- NULL

  return(data.table(user_artists, artist_info)[order(-user_artists$user_scrobbles)])
}
