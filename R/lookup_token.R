# Internal helper: fetch only the matching DataVisToken row in SQL instead of
# collecting the entire DataVisToken table into each Shiny session.
# Base64-suffixed tokens may carry 0, 1, or 2 trailing '=' padding characters.

lookup_datavis_token <- function(token_val, con_aroc_online) {
  token_clean <- gsub("=", "", as.character(token_val)[1], fixed = TRUE)
  if (is.na(token_clean) || !nzchar(token_clean)) {
    return(dplyr::tibble(
      Token = character(0),
      UserName = character(0),
      JsonData = character(0)
    ))
  }

  candidates <- c(
    token_clean,
    paste0(token_clean, "="),
    paste0(token_clean, "==")
  )

  con_aroc_online |>
    dplyr::tbl("DataVisToken") |>
    dplyr::filter(.data$Token %in% !!candidates) |>
    dplyr::select("Token", "UserName", "JsonData") |>
    dplyr::collect()
}
