# The tests replace download() with invented answers, so they need neither
# internet nor last.fm.

lfm <- function(...) {
  charToRaw(enc2utf8(paste0('<?xml version="1.0" encoding="UTF-8"?><lfm status="ok">', ..., "</lfm>")))
}

lfm_error <- function(code, message) {
  charToRaw(sprintf('<lfm status="failed"><error code="%d">%s</error></lfm>', code, message))
}

# value of a parameter in the address of a call
param <- function(url, name) {
  curl::curl_unescape(sub(paste0(".*[&?]", name, "=([^&]*).*"), "\\1", url))
}

# use answer(url) as the answer of last.fm until the end of the test
# returns an environment that counts the calls
mock_lastfm <- function(answer, env = parent.frame()) {
  calls <- new.env()
  calls$urls <- character()
  testthat::local_mocked_bindings(
    download = function(urls) {
      calls$urls <- c(calls$urls, urls)
      lapply(urls, answer)
    },
    .package = "lastfmR", .env = env
  )
  calls
}

quietly <- function(code) {
  old <- options(lastfmR.retry_pause = 0)
  on.exit(options(old))
  utils::capture.output(result <- code)
  result
}

scrobble_page <- function(page, per_page, total, now_playing = FALSE) {
  rows <- seq_len(total)
  rows <- rows[ceiling(rows / per_page) == page]
  lfm(
    sprintf('<recenttracks totalPages="%d" total="%d">', ceiling(total / per_page), total),
    if (now_playing) '<track nowplaying="true"><artist>Now</artist><name>Now</name><album/></track>',
    paste(sprintf(
      '<track><artist>A%d</artist><name>T%d</name><album></album><date uts="%d">x</date></track>',
      rows, rows, 1700000000L - rows
    ), collapse = ""),
    "</recenttracks>"
  )
}
