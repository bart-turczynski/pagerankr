# The values of the four domain and host filters, read once and in one place.
# `pagerank()`, `hits()`, `salsa()` and `filter_links_by_domain()` share it, so
# they accept the same values and stop on the same ones.

#' Read the domain and host filters, or stop on a value that cannot be used.
#'
#' A value that was dropped without a word used to turn its filter off. Every
#' value now either gives a key to compare pages with, or is an error.
#'
#' @param rurl_profile The resolved profile (`.resolve_rurl_params()`) that
#'   cleans the page URLs. A bare host or domain is read under every
#'   `scheme_policy`: the policy is about page URLs.
#' @return A list with the sorted, distinct keys of each option under its own
#'   name, `has_keep_list`, `has_exclude_list`, and `values`: one row per value
#'   as typed, in the order keep, exclude for domains and then for hosts, with
#'   its `kind` and `key`.
#' @keywords internal
#' @noRd
.resolve_url_filters <- function(keep_domains, exclude_domains,
                                 keep_hosts, exclude_hosts,
                                 psl_section, rurl_profile) {
  given <- list(
    keep_domains = keep_domains, exclude_domains = exclude_domains,
    keep_hosts = keep_hosts, exclude_hosts = exclude_hosts
  )
  for (option in names(given)) {
    .check_char_or_null(given[[option]], option)
  }
  values <- data.frame(
    option = rep(names(given), lengths(given)),
    value = as.character(unlist(given, use.names = FALSE))
  )
  values$kind <- ifelse(endsWith(values$option, "_hosts"), "host", "domain")
  values <- .read_filter_values(values, psl_section, rurl_profile)
  .stop_on_unusable_filters(values)
  .stop_on_idle_filters(values)

  keys <- lapply(
    stats::setNames(nm = names(given)),
    function(option) {
      .sort_names(unique(values$key[values$option == option]))
    }
  )
  c(keys, list(
    has_keep_list = any(startsWith(values$option, "keep_")),
    has_exclude_list = any(startsWith(values$option, "exclude_")),
    values = values
  ))
}

#' Are any domain or host filters set?
#' @noRd
.has_url_filters <- function(filters) {
  filters$has_keep_list || filters$has_exclude_list
}

#' Parse the filter values, as written and as page keys.
#'
#' @return `values` with columns `text` (trimmed), `wildcard`, `is_list`,
#'   `host`, `domain`, `is_ip` and `is_suffix`, which describe the value as
#'   written (a leading `*.` aside), and `key` and `key_domain`, which are read
#'   under the profile that cleans the pages. A value without a `key` is
#'   unusable. `domain_works` tells whether `domain` would be usable.
#' @noRd
.read_filter_values <- function(values, psl_section, rurl_profile) {
  text <- trimws(values$value)
  text[is.na(text)] <- ""
  values$text <- text
  if (nrow(values) == 0L) {
    return(cbind(values, data.frame(
      key = character(0), key_domain = character(0)
    )))
  }
  rurl_profile$scheme_policy <- "infer"
  # The host as written: only what drops or respells a part of it is off.
  as_written <- rurl_profile
  as_written$www_handling <- "none"
  as_written$subdomain_levels_to_keep <- NULL
  as_written$host_encoding <- "idna"
  written <- .parse_for_filter(
    sub("^\\*\\.", "", text), psl_section, as_written
  )
  # A path or query may hold any character. An escaped one shows in the host.
  bare <- sub("^([A-Za-z][^/?#]*:)?//", "", text)
  bare <- sub("^[^/?#]*@", "", bare)
  host <- paste(sub("[/?#].*", "", bare), written$host)
  values$wildcard <- grepl("*", host, fixed = TRUE)
  # Two values in one: a comma right after the host, or a second URL.
  values$is_list <- grepl(",", host, fixed = TRUE) |
    grepl("^[^/?#]*/?[[:space:]]*,", bare) |
    grepl("^[^?#]*[,[:space:]][A-Za-z][A-Za-z0-9+.-]*://", bare)
  values$host <- written$host
  values$domain <- written$domain_ascii
  values$is_ip <- !is.na(written$is_ip_host) & written$is_ip_host
  values$is_suffix <- grepl("public-suffix", written$parse_status, fixed = TRUE)

  parsed <- .parse_for_filter(text, psl_section, rurl_profile)
  is_domain <- values$kind == "domain"
  key <- ifelse(is_domain, parsed$domain_ascii, parsed$host)
  # A hostname in a domain option would be widened to its whole domain.
  apex <- .pr_ascii_lower(values$host) == values$domain
  widened <- is_domain & (is.na(apex) | !apex)
  unusable <- values$wildcard | values$is_list | widened | !nzchar(key)
  key[unusable] <- NA_character_
  values$key <- key
  values$key_domain <- parsed$domain_ascii
  # Cleaning can leave no domain: with rurl 3.1, `www.gov.uk` can become
  # `gov.uk`.
  values$domain_works <- !is.na(
    .parse_for_filter(values$domain, psl_section, rurl_profile)$domain_ascii
  )
  values
}

#' Stop when a filter value has no key, listing every such value with a fix.
#' @noRd
.stop_on_unusable_filters <- function(values) {
  bad <- unique(values[is.na(values$key), , drop = FALSE])
  if (nrow(bad) == 0L) {
    return(invisible(NULL))
  }
  fixes <- vapply(seq_len(nrow(bad)), function(i) {
    row <- bad[i, ]
    fix <- if (!nzchar(row$text)) {
      "is empty or missing. Leave it out; `NULL` means no filter."
    } else if (row$is_list) {
      paste(
        "holds more than one. Give several values as a vector:",
        "`c(\"a.com\", \"b.com\")`."
      )
    } else if (row$kind == "domain") {
      .domain_value_fix(row)
    } else {
      .host_value_fix(row)
    }
    paste(.filter_setting(row$option, row$value), fix)
  }, "")
  stop(
    "Domain or host filter values that cannot be used:\n",
    paste("*", unique(fixes), collapse = "\n"),
    call. = FALSE
  )
}

#' Stop when a kept value does nothing beside another value.
#'
#' That is a domain or host that is excluded too, and a host whose domain is
#' kept or excluded.
#' @noRd
.stop_on_idle_filters <- function(values) {
  wins <- "and excluded values always win. Drop one of the two."
  # The kept option, the option that overrules it, the column of the kept
  # value to compare with the other's key, and what the other one does.
  rules <- list(
    list("keep_domains", "exclude_domains", "key", paste("excludes it,", wins)),
    list("keep_hosts", "exclude_hosts", "key", paste("excludes it,", wins)),
    list("keep_hosts", "exclude_domains", "key_domain",
         paste("excludes the whole domain,", wins)),
    list("keep_hosts", "keep_domains", "key_domain", paste(
      "covers it already. Drop the host to keep the domain, or the domain to",
      "keep only the host."
    ))
  )
  values <- unique(values)
  idle <- character(0)
  for (rule in rules) {
    kept <- which(values$option == rule[[1]])
    others <- values[values$option == rule[[2]], , drop = FALSE]
    at <- match(values[[rule[[3]]]][kept], others$key, incomparables = NA)
    hit <- !is.na(at)
    idle <- c(idle, sprintf(
      "* %s does nothing: %s %s",
      .filter_setting(rule[[1]], values$value[kept[hit]]),
      .filter_setting(rule[[2]], others$value[at[hit]]), rule[[4]]
    ))
    # Each value is listed once. It still counts against the hosts under it.
    values$option[kept[hit & rule[[1]] == "keep_hosts"]] <- "listed"
  }
  if (length(idle) > 0L) {
    stop(
      "Domain and host filters that contradict or repeat each other:\n",
      paste(idle, collapse = "\n"),
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' What to write in place of a value of `keep_domains` / `exclude_domains`.
#' @param row One row of `.read_filter_values()`.
#' @noRd
.domain_value_fix <- function(row) {
  if (row$wildcard) {
    return(.wildcard_fix(row))
  }
  if (is.na(row$host)) {
    return(.unreadable_domain_fix(row))
  }
  hosts <- sub("_domains", "_hosts", row$option, fixed = TRUE)
  one_host <- .filter_setting(hosts, .host_value(row))
  if (!is.na(row$domain) && !row$domain_works) {
    return(paste0(
      "has no domain left after cleaning with your `rurl_params`. Use ",
      one_host, "."
    ))
  }
  if (!is.na(row$domain)) {
    return(paste0(
      "is one host. Use ", one_host, " for that host only, or ",
      .filter_setting(row$option, row$domain),
      " for the domain and every subdomain."
    ))
  }
  .no_domain_fix(row, one_host)
}

#' What to write for a host that has no registrable domain.
#' @param one_host The host option that names it.
#' @inheritParams .domain_value_fix
#' @noRd
.no_domain_fix <- function(row, one_host) {
  if (row$is_ip || !grepl(".", row$host, fixed = TRUE)) {
    return(paste0("has no domain. Use ", one_host, "."))
  }
  if (row$is_suffix) {
    return(paste0(
      "is a public suffix that unrelated sites share. Name a domain under ",
      "it, such as \"example.", row$host, "\"."
    ))
  }
  paste0(
    "is under no known public suffix. Check the spelling, or use ", one_host,
    " for that host only."
  )
}

#' The value that names the host of `row` in a host option.
#' @inheritParams .domain_value_fix
#' @noRd
.host_value <- function(row) {
  if (!grepl("/", row$text, fixed = TRUE)) {
    return(row$text)
  }
  # A pasted page URL stands for its host. A one-word name needs its scheme.
  one_word <- .is_one_word(row$host) && !identical(row$host, "localhost")
  paste0(if (one_word) "http://", row$host)
}

#' @inheritParams .domain_value_fix
#' @noRd
.unreadable_domain_fix <- function(row) {
  if (!.is_one_word(row$text)) {
    return("cannot be read. Write a domain like \"example.com\".")
  }
  hosts <- sub("_domains", "_hosts", row$option, fixed = TRUE)
  paste0(
    "is not a full domain. Write it like \"example.com\", or use ",
    .filter_setting(hosts, paste0("http://", row$text)),
    " for a host with a one-word name."
  )
}

#' What to write in place of a value of `keep_hosts` / `exclude_hosts`.
#' @inheritParams .domain_value_fix
#' @noRd
.host_value_fix <- function(row) {
  if (row$wildcard) {
    return(.wildcard_fix(row))
  }
  if (.is_one_word(row$text)) {
    return(paste0(
      "is not a full host. Write it like \"www.example.com\", or add the ",
      "scheme to a one-word name: \"http://", row$text, "\"."
    ))
  }
  "cannot be read. Write a host like \"www.example.com\"."
}

#' @inheritParams .domain_value_fix
#' @noRd
.wildcard_fix <- function(row) {
  domains <- sub("_hosts", "_domains", row$option, fixed = TRUE)
  hosts <- sub("_domains", "_hosts", row$option, fixed = TRUE)
  paste0(
    "has a wildcard, which no filter takes. ",
    if (row$domain_works) {
      paste0(
        "Use ", .filter_setting(domains, row$domain),
        " for the domain and every subdomain",
        if (!identical(.pr_ascii_lower(row$host), row$domain)) {
          paste0(", or ", .filter_setting(hosts, row$host), " for that host")
        },
        "."
      )
    } else {
      "Name each domain or host in full."
    }
  )
}

.is_one_word <- function(text) grepl("^[[:alnum:]_-]+$", text)

.filter_setting <- function(option, value) {
  shown <- ifelse(is.na(value), "NA", paste0("\"", value, "\""))
  paste0("`", option, " = ", shown, "`", recycle0 = TRUE)
}
