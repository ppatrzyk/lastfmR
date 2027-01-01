test_that("scrobbles are complete for any page size", {
  for (per_page in c(2, 200, 1000)) {
    mock_lastfm(function(url) scrobble_page(as.integer(param(url, "page")), per_page, 7, now_playing = TRUE))
    scrobbles <- quietly(get_scrobbles("user"))
    expect_equal(scrobbles$track, paste0("T", 1:7))
  }
  expect_s3_class(scrobbles$date, "POSIXct")
  expect_equal(format(scrobbles$date[1]), "2023-11-14 22:13:19")
  expect_true(all(is.na(scrobbles$album)))
})

test_that("the time zone changes how dates show, not the instant", {
  mock_lastfm(function(url) scrobble_page(1, 10, 1))
  scrobbles <- quietly(get_scrobbles("user", timezone = "America/Guayaquil"))
  expect_equal(format(scrobbles$date), "2023-11-14 17:13:19")
  expect_equal(as.numeric(scrobbles$date), 1699999999)
})

test_that("a scrobble without date keeps its row", {
  mock_lastfm(function(url) lfm(
    '<recenttracks totalPages="1" total="2">',
    '<track><artist>A</artist><name>No date</name><album>X</album></track>',
    '<track><artist>B</artist><name>Dated</name><album>Y</album><date uts="1700000000">x</date></track>',
    '</recenttracks>'
  ))
  scrobbles <- quietly(get_scrobbles("user"))
  expect_equal(is.na(scrobbles$date), c(TRUE, FALSE))
  expect_equal(scrobbles$track, c("No date", "Dated"))
})

test_that("a user without scrobbles gets an empty table", {
  mock_lastfm(function(url) lfm('<recenttracks totalPages="0" total="0"></recenttracks>'))
  expect_equal(nrow(quietly(get_scrobbles("user"))), 0)
})

test_that("temporary errors are tried again", {
  attempts <- 0
  calls <- mock_lastfm(function(url) {
    attempts <<- attempts + 1
    switch(attempts, NULL, lfm_error(29, "Rate limit exceeded"), scrobble_page(1, 10, 3))
  })
  expect_equal(nrow(quietly(get_scrobbles("user"))), 3)
  expect_length(calls$urls, 3)
})

test_that("pages that never arrive are reported", {
  mock_lastfm(function(url) {
    page <- as.integer(param(url, "page"))
    if (page == 2) charToRaw("<html>Bad gateway") else scrobble_page(page, 2, 6)
  })
  expect_warning(scrobbles <- quietly(get_scrobbles("user")), "1 of 3 pages are missing")
  expect_equal(scrobbles$track, paste0("T", c(1, 2, 5, 6)))
})

test_that("last.fm's reason is shown, and final errors are not tried again", {
  calls <- mock_lastfm(function(url) lfm_error(17, "Login: User required to be logged in"))
  expect_error(quietly(get_scrobbles("user")), "User required to be logged in")
  expect_error(quietly(get_similar("Artist")), "User required to be logged in")
  expect_length(calls$urls, 2)
})

test_that("only the first 10,000 tracks are requested", {
  calls <- mock_lastfm(function(url) lfm(
    '<toptracks totalPages="100" total="50000">',
    strrep('<track><name>T</name><listeners>1</listeners><playcount>3000000000</playcount></track>', 500),
    '</toptracks>'
  ))
  expect_warning(tracks <- quietly(get_tracks("Artist")), "first 10000 of 50000")
  expect_length(calls$urls, 20)
  expect_equal(nrow(tracks), 10000)
  expect_equal(tracks$scrobbles[1], 3e9)
})

test_that("your own key is used when LASTFM_API_KEY is set", {
  withr::local_envvar(LASTFM_API_KEY = "mine")
  calls <- mock_lastfm(function(url) scrobble_page(1, 10, 1))
  quietly(get_scrobbles("user"))
  expect_equal(param(calls$urls[1], "api_key"), "mine")
})

test_that("a refused package key says how to set your own", {
  withr::local_envvar(LASTFM_API_KEY = NA)
  mock_lastfm(function(url) lfm_error(10, "Invalid API key"))
  expect_error(quietly(get_scrobbles("user")), "LASTFM_API_KEY")
})
