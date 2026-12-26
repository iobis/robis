use_cache <- function() {
  getOption("robis_use_cache", FALSE)
}

api_url <- function() {
  getOption("robis_api_url", "https://api.obis.org/")
}

page_size <- function() {
  getOption("robis_page_size", 5000)
}

handle_date <- function(date) {
  if (!is.null(date) && is(date, "Date")) {
    return(as.character(date))
  } else {
    return(date)
  }
}

handle_logical <- function(b) {
  if (!is.null(b)) {
    return(tolower(as.character(b)))
  } else {
    return(NULL)
  }
}

handle_vector <- function(x) {
  if (!is.null(x)) {
    return(paste0(x, collapse = ","))
  } else {
    return(x)
  }
}

handle_fields <- function(x) {
  if (!is.null(x)) {
    if (!("id" %in% x)) {
      x <- c("id", x)
    }
    return(paste0(x, collapse = ","))
  } else {
    return(x)
  }
}

handle_request_error <- function(e) {
  message("Error: Failed to connect to the OBIS API. If the problem persists, please contact helpdesk@obis.org.")
  return(invisible(NULL))
}

http_request <- function(method, path, query, verbose=FALSE) {
  if (!curl::has_internet()) {
    message("Error: No internet connection.")
    return(invisible(NULL))
  }
  if (use_cache()) {
    if (!requireNamespace("httpcache", quietly = TRUE)) {
      message("Error: Package 'httpcache' is required when caching is enabled. Install it with install.packages(\"httpcache\").")
      return(invisible(NULL))
    }
    get <- httpcache::GET
    post <- httpcache::POST
  } else {
    get <- httr::GET
    post <- httr::POST
  }
  url <- paste0(api_url(), path)
  if (method == "GET") {
    result <- tryCatch(
      get(url, user_agent("robis - https://github.com/iobis/robis"), query = query),
      error = handle_request_error
    )
  } else if (method == "POST") {
    result <- tryCatch(
      post(url, user_agent("robis - https://github.com/iobis/robis"), body = query),
      error = handle_request_error
    )
  }
  if (!is.null(result)) {
    if (verbose) {
      log_request(result)
    }
    if (httr::http_error(result)) {
      message("Error: The OBIS API was not able to process your request. If the problem persists, please contact helpdesk@obis.org.")
      result <- invisible(NULL)
    }
  }
  return(result)
}

log_request <- function(result) {
  message(paste0("URL: ", result$request$url))
  message(paste0("Status: ", result$status_code))
  message(paste0("Age: ", result$headers$age))
  message(paste0("Time: ", result$times[["total"]]))
}

empty_cols <- function(df) {
  return(sapply(df, function(k) {
    all(is.na(k))
  }))
}

log_progress <- function(count, total) {
  if (total > 0) {
    pct <- floor(count / total * 100)
    if (pct > 100) pct <- 100
  } else {
    pct <- 100
  }
  message(paste0("\rRetrieved ", count, " records of approximately ", total, " (", pct, "%)", sep = ""), appendLF = FALSE)
}

get_dwc_fields <- function(url) {
  cont <- xml2::read_xml(content(GET(url), "text", encoding = "utf-8"))
  cont %>%
    xml_ns_strip() %>%
    xml_find_all("//property") %>%
    xml_attr("name")
}

fast_unnest <- function(dt, fields, column) {
  dt[, unlist(get(column), recursive = FALSE), by = mget(fields)]
}

get_extension_cols = function(extension) {
  if (extension == "DNADerivedData") {
    return(get_dwc_fields("https://rs.gbif.org/extension/gbif/1.0/dna_derived_data_2021-07-05.xml"))
  } else if (extension == "MeasurementOrFact") {
    return(get_dwc_fields("https://rs.gbif.org/extension/obis/extended_measurement_or_fact.xml"))
  }
}

get_extension_cols_cached <- memoise(get_extension_cols)

utils::globalVariables(c("where", "givenname", "surname", "organization", "name", ":="))

clean_extension_table <- function(df, extension) {
  cols <- get_extension_cols_cached(extension)
  if (is.data.frame(df)) {
    df <- df %>%
      select(where(~!all(is.na(.x))))
    missing_cols <- setdiff(cols, names(df))
    df[missing_cols] <- as.character(NA)
    df %>%
      select(all_of(c(cols, "level")))
  } else {
    NULL
  }
}

#' Extract extension records from occurrence data with nested extension column.
#'
#' @usage unnest_extension(df, extension, fields = "id")
#' @param df the occurrence dataframe.
#' @param extension the extension type (e.g. `MeasurementOrFact`, `DNADerivedData`).
#' @param fields columns from the occurrence dataframe to include.
#' @return The extension records.
#' @export
unnest_extension <- function(df, extension, fields = "id") {
  if (extension == "MeasurementOrFact") {
    column <- "mof"
  } else if (extension == "DNADerivedData") {
    column <- "dna"
  }
  fields <- unique(c("id", fields))
  if ("id" %in% names(df) & column %in% names(df)) {
    if (is.list(df[,column])) {
      dt <- df %>%
        select(all_of(c(fields, column))) %>%
        filter(!sapply(.data[[column]], is.null)) %>%
        mutate({{column}} := lapply(.data[[column]], clean_extension_table, extension)) %>%
        as.data.table()
      dt %>%
        fast_unnest(fields, column) %>%
        as_tibble()
    } else {
      tibble()
    }
  }
}

#' Generate citations for OBIS datasets.
#'
#' Pass the result of [dataset()] or a vector of OBIS dataset identifiers
#' to use the publisher's citation. If it is missing, a citation is built
#' from the dataset metadata, using creators, contacts and metadata providers.
#' To customize a citation, supply all four arguments.
#'
#' @param title A data frame returned by [dataset()], a character vector of
#'   OBIS dataset identifiers, or the title for a custom citation.
#' @param published The publication date for a custom citation.
#' @param url The dataset URL for a custom citation.
#' @param contacts A data frame of contacts for a custom citation.
#' @return One citation per dataset, in input order. Missing citations with
#'   insufficient metadata are returned as \code{NA}.
#' @examples
#' \dontrun{
#' surveys <- dataset(scientificname = "Tellinidae")
#' generate_citation(surveys)
#' generate_citation(surveys$id[1])
#' }
#' @export
generate_citation <- function(title, published = NULL, url = NULL, contacts = NULL) {
  if (is.null(published) && is.null(url) && is.null(contacts)) {
    return(dataset_citations(title))
  }
  if (is.null(published) || is.null(url) || is.null(contacts)) {
    stop("Provide title, published, url and contacts for a custom citation.")
  }

  title <- gsub("\\.$", "", title)
  published <- substr(published, 1, 10)
  url <- url
  names_list <- contacts %>%
    select(givenname, surname, organization) %>%
    distinct() %>%
    arrange(surname) %>%
    mutate(givenname = ifelse(!is.na(givenname), paste0(substr(givenname, 1, 1), "."), NA)) %>%
    rowwise() %>%
    mutate(name = ifelse(is.na(surname), organization, paste0(na.omit(c(surname, givenname)), collapse = ", "))) %>%
    pull(name) %>%
    paste0(collapse = ", ")
  names_list <- gsub("\\.$", "", names_list)
  glue("{names_list}. {title}. Published {published}. {url}.")
}

dataset_citations <- function(x) {
  if (is.character(x)) {
    if (!length(x)) return(character())
    ids <- tolower(x)
    if (anyNA(ids) || !all(grepl("^[a-f0-9]{8}-([a-f0-9]{4}-){3}[a-f0-9]{12}$", ids))) {
      stop("Expected OBIS dataset identifiers or the result of dataset().")
    }
    x <- dataset(datasetid = unique(ids))
    if (is.null(x)) stop("Could not retrieve dataset metadata.")
    index <- match(ids, x[["id"]])
    if (anyNA(index)) stop("Dataset not found: ", paste(unique(ids[is.na(index)]), collapse = ", "))
    x <- x[index, , drop = FALSE]
  }

  if (!is.data.frame(x)) stop("Expected the result of dataset() or dataset identifiers.")
  if (!nrow(x)) return(character())
  citations <- as.character(x[["citation"]])
  if (!length(citations)) citations <- rep(NA_character_, nrow(x))
  citations[!nzchar(trimws(citations))] <- NA_character_

  for (i in which(is.na(citations))) {
    people <- x[["contacts"]][[i]]
    if (!is.data.frame(people) || !all(c("surname", "givenname", "organization") %in% names(people))) next
    if ("type" %in% names(people)) {
      people <- people[people$type %in% c("creator", "contact", "metadataProvider"), , drop = FALSE]
    }
    people$surname[!nzchar(trimws(people$surname))] <- NA_character_
    people$organization[!nzchar(trimws(people$organization))] <- NA_character_
    people <- people[!is.na(people$surname) | !is.na(people$organization), , drop = FALSE]
    fields <- c(x[["title"]][i], x[["published"]][i], x[["url"]][i])
    if (!nrow(people) || length(fields) != 3 || anyNA(fields) || any(!nzchar(trimws(fields)))) next
    citations[i] <- generate_citation(x$title[i], x$published[i], x$url[i], people)
  }
  citations
}

#' @keywords internal
#validate keyword search logic for datasets
validate_keyword <- function(keyword) {
  if (!is.character(keyword) || length(keyword) != 1) {
    stop("Keyword must be a single string.")
  }

  # Unbalanced quotes
  if (stringr::str_count(keyword, '"') %% 2 != 0) {
    warning("Unbalanced double quotes detected in keyword string.")
  }

  # Discourage uppercase OR / AND / NOT if used literally
  if (grepl("\\b(AND|OR|NOT)\\b", keyword)) {
    warning("Avoid using uppercase logical operators like AND/OR/NOT. Use symbolic forms instead: +, |, -.")
  }

  # Double-sided wildcards are unsupported
  if (grepl("\\*[^*]+\\*", keyword)) {
    warning("Double-sided wildcards (e.g. *star*) are not supported.")
  }

  # Encourage quotes for phrases
  if (grepl("\\b(coral reef|blue whale|deep sea)\\b", keyword) &&
      !grepl('"[^"]*(coral reef|blue whale|deep sea)[^"]*"', keyword)) {
    warning("Consider quoting multi-word terms for exact matches, e.g., \"coral reef\".")
  }

  invisible(TRUE)
}
