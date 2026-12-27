# Under WHATWG parsing, rurl's host_encoding = "keep" leaves a Unicode host in
# Unicode up to rurl 3.1.0, and gives the ASCII host later (RURL-ofortppo). The
# tests hold for both, so they ask rurl which one is installed. The answer
# comes from the output, not the version: development versions before and after
# the change are all 3.1.0.9000.
rurl_keep_folds_idn <- function() {
  host <- rurl::safe_parse_urls(
    "http://m\u00fcnchen.de/",
    url_standard = "whatwg", host_encoding = "keep"
  )$host
  # Any third answer is a new rurl reading, not one of the two known ones.
  stopifnot(host %in% c("m\u00fcnchen.de", "xn--mnchen-3ya.de"))
  identical(host, "xn--mnchen-3ya.de")
}

# The name of a page whose query has a plus sign: up to rurl 3.1.x the plus
# comes out as `%2B`, later it stays (rurl#82).
rurl_name_of_plus <- function() {
  name <- rurl::get_clean_url(
    "https://example.com/s?q=a+b",
    url_standard = "whatwg", query_handling = "filter"
  )
  stopifnot(name %in% paste0("https://example.com/s?q=a", c("%2B", "+"), "b"))
  name
}

# Whether `www_handling = "strip"` keeps the `www.` that a public suffix needs
# to be a domain: `gov.uk` up to rurl 3.1.x, `www.gov.uk` later (rurl#90).
rurl_strip_keeps_domain <- function() {
  host <- rurl::safe_parse_urls(
    "https://www.gov.uk/", url_standard = "whatwg", www_handling = "strip"
  )$host
  stopifnot(host %in% c("gov.uk", "www.gov.uk"))
  identical(host, "www.gov.uk")
}

# What `www_handling = "strip"` leaves of `https://www.www.example.com/`: one
# `www.` up to rurl 3.1.x, none later (rurl#136).
rurl_strip_www_www <- function() {
  url <- rurl::get_clean_url(
    "https://www.www.example.com/", url_standard = "whatwg",
    www_handling = "strip"
  )
  stopifnot(url %in% paste0("https://", c("www.", ""), "example.com/"))
  url
}

# Whether a query keeps the text of the source, as `?print`, which was
# `?print=` up to rurl 3.1.x (rurl#134).
rurl_keeps_query_text <- function() {
  url <- rurl::get_clean_url(
    "https://example.com/a?print", url_standard = "whatwg",
    query_handling = "filter"
  )
  stopifnot(url %in% paste0("https://example.com/a?print", c("", "=")))
  !endsWith(url, "=")
}
