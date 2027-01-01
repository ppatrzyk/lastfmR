#' @import data.table
#' @importFrom curl curl_escape curl_fetch_multi multi_run new_pool
#' @importFrom utils setTxtProgressBar txtProgressBar
#' @importFrom xml2 read_xml xml_attr xml_find_all xml_find_first xml_text
NULL

#api variables
api_root <- "https://ws.audioscrobbler.com/2.0/?method="
default_api_key <- "23fadd845ffb9a4ece7caeaecd74c94e"

# last.fm's own temporary errors: operation failed, offline, temporary error, rate limit
temporary_errors <- c(8L, 11L, 16L, 29L)

# the user's own key, if LASTFM_API_KEY is set, and otherwise the key of the package
api_key <- function() {
  Sys.getenv("LASTFM_API_KEY", unset = default_api_key)
}

# build the addresses of API calls, one for each value of the longest parameter
build_urls <- function(method, ...) {
  params <- c(list(...), api_key = api_key())
  pairs <- Map(function(name, value) paste0("&", name, "=", curl_escape(value)), names(params), params)
  do.call(paste0, c(api_root, method, unname(pairs)))
}

# download addresses at the same time
# returns a list with the content of each answer, or NULL if there was none
download <- function(urls) {
  contents <- vector("list", length(urls))
  pool <- new_pool()
  lapply(seq_along(urls), function(i) {
    curl_fetch_multi(
      urls[i],
      pool = pool,
      done = function(response) contents[[i]] <<- response$content,
      fail = function(message) NULL
    )
  })
  multi_run(pool = pool)
  return(contents)
}

# what fetch() returns in place of data when last.fm gives none
failure <- function(message, code = NA_integer_, temporary = FALSE) {
  structure(list(message = message, code = code, temporary = temporary), class = "lastfm_failure")
}
is_failure <- function(x) inherits(x, "lastfm_failure")

# turn the content of an answer into data with the function extract
read_answer <- function(content, extract) {
  if (is.null(content)) {
    return(failure("no answer from last.fm", temporary = TRUE))
  }
  parsed_xml <- tryCatch(read_xml(content), error = function(e) NULL)
  if (is.null(parsed_xml)) {
    return(failure("unreadable answer from last.fm", temporary = TRUE))
  }
  if (!identical(xml_attr(parsed_xml, "status"), "ok")) {
    error <- xml_find_first(parsed_xml, "./error")
    code <- as.integer(xml_attr(error, "code"))
    message <- xml_text(error)
    # say what to do when last.fm refuses the key of the package
    if (grepl("API key", message) && !nzchar(Sys.getenv("LASTFM_API_KEY"))) {
      message <- paste0(message, ". Set your own key with Sys.setenv(LASTFM_API_KEY = \"your key\")")
    }
    return(failure(message, code, temporary = code %in% temporary_errors))
  }
  extract(parsed_xml)
}

# download addresses in batches of 100 and try again the ones with temporary errors
# the wait before each new try can be set, in seconds, with options(lastfmR.retry_pause = )
# returns a list with the data, or the failure, of each address
fetch <- function(urls, extract, tries = 3, show_progress = TRUE) {
  results <- vector("list", length(urls))
  pending <- seq_along(urls)
  if (show_progress) {
    pb <- txtProgressBar(min = 0, max = length(urls), style = 3)
    on.exit(close(pb))
  }
  for (try in seq_len(tries)) {
    if (try > 1) Sys.sleep(getOption("lastfmR.retry_pause", 5) * (try - 1))
    for (batch in split(pending, ceiling(seq_along(pending) / 100))) {
      results[batch] <- lapply(download(urls[batch]), read_answer, extract = extract)
      if (show_progress) setTxtProgressBar(pb, max(batch))
    }
    pending <- pending[vapply(results[pending], function(x) is_failure(x) && x$temporary, logical(1))]
    if (length(pending) == 0) break
  }
  return(results)
}

# download all pages of a method that returns a list
# container is the node that holds the entries and says how many pages there are
fetch_pages <- function(method, container, extract, ..., max_entries = Inf) {
  # last.fm can return fewer entries per page than requested
  first <- fetch(
    build_urls(method, ..., limit = 1000, page = 1),
    function(parsed_xml) {
      node <- xml_find_first(parsed_xml, paste0("./", container))
      list(
        data = extract(node),
        pages = as.integer(xml_attr(node, "totalPages")),
        total = as.integer(xml_attr(node, "total"))
      )
    },
    show_progress = FALSE
  )[[1]]
  if (is_failure(first)) {
    stop("last.fm returned no data: ", first$message, call. = FALSE)
  }

  pages <- first$pages
  if (isTRUE(first$total > max_entries)) {
    pages <- min(pages, ceiling(max_entries / nrow(first$data)))
    warning(sprintf("Only the first %d of %d entries returned", max_entries, first$total), call. = FALSE)
  }
  if (is.na(pages) || pages < 2) {
    return(first$data)
  }

  rest <- fetch(
    build_urls(method, ..., limit = 1000, page = 2:pages),
    function(parsed_xml) extract(xml_find_first(parsed_xml, paste0("./", container)))
  )
  failed <- vapply(rest, is_failure, logical(1))
  if (any(failed)) {
    warning(sprintf(
      "%d of %d pages are missing from the result: %s",
      sum(failed), pages, rest[failed][[1]]$message
    ), call. = FALSE)
  }
  return(rbindlist(c(list(first$data), rest[!failed])))
}

# text of one child of each entry, NA if an entry doesn't have it
child_text <- function(entries, name) {
  xml_text(xml_find_first(entries, paste0("./", name)))
}
