# The one place where pagerank(), hits(), salsa(), simulate_changes(),
# resolve_links() and audit_content_links() turn a URL into its page. Links,
# redirects, canonicals, status codes, noindex rows, priors, the pages that
# filters read and the changes to simulate all go through .name_pages(), so a
# row counts whichever way it spells its URL. The other resolvers and the audits
# of redirects and canonicals compare URLs as written.

#' How one call names the pages of its URLs
#'
#' @param clean_urls Whether to clean the URLs. If not, a URL is its own name.
#' @param rurl_params The caller's `rurl_params`.
#' @return A list for `.name_pages()`: `clean`, and `profile`, what
#'   `.resolve_rurl_params()` makes of `rurl_params`.
#' @noRd
.page_naming <- function(clean_urls, rurl_params = list()) {
  list(clean = clean_urls, profile = .resolve_rurl_params(rurl_params))
}


#' Name the page of every URL, and keep the URL
#'
#' A token that is no URL is its own name. `NA` stays `NA`, and so is a blank
#' URL.
#' @param urls URLs from any table.
#' @param naming From `.page_naming()`.
#' @param fold_map With a map from `.compose_fold_map()`, the page is the one
#'   that redirects and canonicals lead to.
#' @return A data frame with a row for each of `urls`: `url`, as given or `NA`,
#'   and `page`.
#' @noRd
.name_pages <- function(urls, naming, fold_map = NULL) {
  urls <- .blank_as_na(urls)
  page <- urls
  if (naming$clean) {
    page <- .clean_one_url_column(urls, naming$profile)
  }
  if (length(fold_map) > 0L) {
    page <- .apply_fold_map(page, fold_map)
  }
  list2DF(list(url = urls, page = page))
}


#' Put the page names into the URL columns of a table
#'
#' @param df A data frame or `NULL`.
#' @param cols Its URL columns.
#' @return A list: `table`, and `urls`, what `.name_pages()` gave for each of
#'   `cols`. A column without a single URL keeps its type.
#' @noRd
.name_table <- function(df, naming, cols = .url_cols_of(df)) {
  urls <- lapply(
    stats::setNames(nm = cols), function(col) .name_pages(df[[col]], naming)
  )
  for (col in cols) {
    page <- urls[[col]]$page
    if (naming$clean && !all(is.na(urls[[col]]$url))) {
      df[[col]] <- page
    }
    if (anyNA(page)) df[[col]][is.na(page)] <- NA
  }
  list(table = df, urls = urls)
}


#' For each page, the URL to read its host from
#'
#' Cleaning can take away what a host is read from. Without its scheme,
#' `intranet/a` is no URL any more, and a `www.` that was removed once would be
#' removed again. The URL as given still has both.
#'
#' Only links count, and the pages that a fold leads to from there. An unrelated
#' redirect could otherwise turn an opaque token into a host, just because its
#' target has the same name.
#' @param urls The `urls` of `.clean_pipeline_urls()`.
#' @param fold From `.compose_fold_map()`, `NULL` without redirects and
#'   canonicals.
#' @param profile The `profile` of `.page_naming()`.
#' @return A data frame like that of `.name_pages()`, with a row for each page
#'   that some URL spells differently. `NULL` when the names can be read.
#' @noRd
.readable_urls <- function(urls, fold, profile) {
  if (!.drops_scheme(profile) && identical(profile$www_handling, "none")) {
    return(NULL)
  }
  found <- c(
    urls$links, .fold_targets(urls, fold, c(urls$links$from$page,
                                            urls$links$to$page))
  )
  found <- list2DF(list(
    url = unlist(lapply(found, `[[`, "url"), use.names = FALSE),
    page = unlist(lapply(found, `[[`, "page"), use.names = FALSE)
  ))
  found <- found[which(found$url != found$page), , drop = FALSE]
  found[!duplicated(found$page), , drop = FALSE]
}


#' The targets of the redirects and canonicals that pages follow
#'
#' Several rows can state the hop that was taken, each in its own spelling.
#' @param pages The pages that set out.
#' @return A list of data frames like that of `.name_pages()`.
#' @noRd
.fold_targets <- function(urls, fold, pages) {
  if (length(fold$map) == 0L) {
    return(list())
  }
  taken <- .hops_taken(fold, pages)
  tables <- c(canonical = "canonicals", redirect = "redirects")
  lapply(names(tables), function(signal) {
    hops <- taken[taken$signal == signal, , drop = FALSE]
    given <- urls[[tables[[signal]]]]
    led_to <- hops$to[match(given$from$page, hops$from)]
    given$to[which(given$to$page == led_to), , drop = FALSE]
  })
}
