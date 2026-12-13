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
