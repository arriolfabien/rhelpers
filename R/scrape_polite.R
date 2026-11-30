#' Politely scrape static or JavaScript-rendered web pages
#'
#' Checks `robots.txt`, enforces per-domain delays, skips disallowed or
#' failing URLs with warnings, and returns parsed HTML or live browser objects.
#' In any project script, keep `urls` and `live` right above the call:
#'
#' ```r
#' library(rhelpers)
#'
#' # =========================================================================
#' # ONLY CHANGE THESE TWO LINES BELOW ----
#' # =========================================================================
#' urls <- c("[https://quotes.toscrape.com/](https://quotes.toscrape.com/)")
#' live <- FALSE # TRUE uses Brave via CHROMOTE_CHROME; FALSE uses httr2
#' pages <- scrape_polite(urls, live = live)
#' pages
#' ```
#'
#' @param urls Character vector of target URLs.
#' @param user_agent User-Agent string sent in requests and checked against `robots.txt`.
#' @param min_delay Minimum delay in seconds between requests to the same domain.
#' @param live Logical; if `TRUE`, uses `rvest::read_html_live()` instead of `httr2`.
#'
#' @return A named list of parsed HTML objects for URLs that succeeded.
#' @examples
#' \dontrun{
#' library(rhelpers)
#'
#' # =========================================================================
#' # ONLY CHANGE THESE TWO LINES BELOW ----
#' # =========================================================================
#' urls <- c("https://quotes.toscrape.com/")
#' live <- FALSE # TRUE uses Brave via CHROMOTE_CHROME; FALSE uses httr2
#' pages <- scrape_polite(urls, live = live)
#' pages
#' }
#' @export
#'
# =========================================================================
# CREATING BOw_CHECK() FUNCTION TO CHECK SCRAPE ABILITY ----
# (SIMILAR TO DEPRECATED BOW() FUNCTION)
# =========================================================================
scrape_polite <- function(
  urls,
  user_agent = "R-PoliteScraper/1.0",
  min_delay = 5,
  live = FALSE
) {
  last_hit <- new.env(parent = emptyenv())

  fetch_one <- function(url) {
    tryCatch(
      {
        parsed <- xml2::url_parse(url)
        if (is.na(parsed$scheme) || is.na(parsed$server) ||
            !parsed$scheme %in% c("http", "https") || parsed$server == "") {
          stop("Invalid or unsupported URL: ", url, call. = FALSE)
        }

        domain <- paste0(parsed$scheme, "://", parsed$server)
        path <- ifelse(is.na(parsed$path) || parsed$path == "", "/", parsed$path)

        rtxt <- robotstxt::robotstxt(domain = domain, warn = FALSE)

        if (!isTRUE(rtxt$check(paths = path, bot = user_agent))) {
          warning("Disallowed by robots.txt, skipping: ", url, call. = FALSE)
          return(NULL)
        }

        cd <- rtxt$crawl_delay
        bot_cd <- suppressWarnings(as.numeric(cd$value[cd$useragent %in% c(user_agent, "*")]))
        delay <- max(c(min_delay, bot_cd), na.rm = TRUE)

        if (exists(domain, envir = last_hit)) {
          wait <- delay - as.numeric(difftime(Sys.time(), last_hit[[domain]], units = "secs"))
          if (wait > 0) Sys.sleep(wait)
        }

        if (live) {
          page <- rvest::read_html_live(url)
        } else {
          page <- httr2::request(url) |>
            httr2::req_user_agent(user_agent) |>
            httr2::req_retry(max_tries = 3) |>
            httr2::req_perform() |>
            httr2::resp_body_html()
        }

        last_hit[[domain]] <- Sys.time()
        page
      },
      error = function(e) {
        warning("Skipping ", url, " due to error: ", conditionMessage(e), call. = FALSE)
        NULL
      }
    )
  }

  urls |>
    purrr::set_names() |>
    purrr::map(fetch_one) |>
    purrr::compact()
}