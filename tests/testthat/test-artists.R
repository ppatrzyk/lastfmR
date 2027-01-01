artist_answer <- function(url) {
  artist <- param(url, "artist")
  if (artist == "Nobody") return(lfm_error(6, "The artist you supplied could not be found"))
  lfm(
    "<artist><name>x</name><stats><listeners>5</listeners><playcount>",
    if (artist == "Big") "3500000000" else "1000",
    "</playcount></stats><tags><tag><name>rock</name></tag><tag><name>pop</name></tag></tags></artist>"
  )
}

test_that("artist information keeps the order of the artists", {
  mock_lastfm(artist_answer)
  expect_warning(
    info <- quietly(get_artist_info(c("Big", "Nobody", "Small"))),
    "artist Nobody: The artist you supplied could not be found"
  )
  expect_equal(info$artist, c("Big", "Nobody", "Small"))
  expect_equal(info$global_scrobbles, c(3.5e9, NA, 1000))
  expect_equal(info$artist_tags, c("rock; pop", NA, "rock; pop"))
})

test_that("more than 100 artists are downloaded in several batches", {
  mock_lastfm(artist_answer)
  info <- quietly(get_artist_info(paste("Artist", 1:250)))
  expect_equal(info$artist, paste("Artist", 1:250))
  expect_false(anyNA(info))
})

test_that("artist names with symbols and accents reach last.fm unchanged", {
  artists <- c("Simon & Garfunkel", "AC/DC", "Bj\u00f6rk", "+44", "Sunn O)))")
  calls <- mock_lastfm(function(url) lfm('<toptracks totalPages="1" total="0"/>'))
  for (artist in artists) quietly(get_tracks(artist))
  expect_equal(param(calls$urls, "artist"), artists)
})

test_that("tags work with repeated and untagged artists", {
  mock_lastfm(function(url) {
    artist <- param(url, "artist")
    if (artist == "Untagged") return(lfm("<toptags/>"))
    lfm("<toptags><tag><count>100</count><name>", artist, " tag</name></tag></toptags>")
  })
  expect_warning(tags <- quietly(get_tags(c("A", "A", "Untagged", "B"))), "Untagged has no tags")
  expect_equal(tags$artist, c("A", "A", "B"))
  expect_equal(tags$tag, c("A tag", "A tag", "B tag"))
  expect_equal(tags$tag_freq, c(100L, 100L, 100L))
})

test_that("similarity is a number", {
  mock_lastfm(function(url) lfm(
    '<similarartists artist="A"><artist><name>B</name><match>0.5</match></artist></similarartists>'
  ))
  expect_equal(quietly(get_similar("A")), data.table::data.table(From = "A", To = "B", match = 0.5))
})

test_that("library information is sorted by the user's scrobbles", {
  mock_lastfm(function(url) {
    if (!grepl("library.getartists", url, fixed = TRUE)) return(artist_answer(url))
    lfm(
      '<artists totalPages="1" total="2"><artist><name>Small</name><playcount>1</playcount></artist>',
      '<artist><name>Big</name><playcount>9</playcount></artist></artists>'
    )
  })
  library_info <- quietly(get_library_info("user"))
  expect_equal(library_info$artist, c("Big", "Small"))
  expect_equal(library_info$user_scrobbles, c(9L, 1L))
  expect_equal(library_info$global_scrobbles, c(3.5e9, 1000))
  expect_named(quietly(get_library_info("user", user_scrobbles_only = TRUE)), c("artist", "user_scrobbles"))
})
