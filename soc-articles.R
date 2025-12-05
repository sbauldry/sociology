### Purpose: gather information on journal articles
### Author:  S Bauldry
### Date:    Dec 4, 2025

library(tidyverse)
library(rcrossref)

### function to download articles and process them for export
articles <- function(issn, from_date = "2021-01-01", limit = 1000,
                     include_abstract = TRUE) {
  d1 <- cr_journals(issn = issn, works = TRUE, limit = limit, 
                    filter = c(from_pub_date = from_date))
  d2 <- d1$data |>
    mutate(
      authors = map_chr(author, function(x) {
        if (is.null(x) || nrow(x) == 0) {
          return(NA_character_)
        }
        author_names <- paste(x$given, x$family)
        paste(author_names, collapse = "; ")
      }),
      year = as.numeric(substr(published.print, 1, 4))
    ) |>
    filter(!is.na(authors)) |>
    filter(is.na(page) |
             as.numeric(str_extract(page, "^[0-9]+")) <= 
             as.numeric(str_extract(page, "[0-9]+$")) - 5) |>
    arrange(desc(volume), desc(issue))
  
  if (include_abstract) {
    d2 <- d2 |>
      select(authors, year, title, volume, issue, page, abstract)
  } else {
    d2 <- d2 |>
      select(authors, year, title, volume, issue, page)
  }
  return(d2)
}

### gather articles from selected journals
jhsb <- articles(issn = "0022-1465", from_date = "2021-01-01")
asr  <- articles(issn = "0003-1224", from_date = "2024-01-01")
ajs  <- articles(issn = "0002-9602", from_date = "2024-01-01", include_abstract = F)
