test_that("sanitize_log_error redacts credentials, tokens, newlines and truncates", {
  err <- simpleError(paste0(
    "ODBC failed; UID=svc_aroc; PWD=SuperSecret123!; ",
    "@TokenToDelete = N'abc-123_user=='; query token=xyz999\nline2 ",
    strrep("a", 300)
  ))
  out <- arocAuth:::sanitize_log_error(err, max_chars = 160L)

  expect_false(grepl("SuperSecret123", out, fixed = TRUE))
  expect_false(grepl("svc_aroc", out, fixed = TRUE))
  expect_false(grepl("abc-123_user", out, fixed = TRUE))
  expect_false(grepl("xyz999", out, fixed = TRUE))
  expect_false(grepl("[\r\n]", out))
  expect_true(grepl("UID=\\[REDACTED\\]", out))
  expect_true(grepl("PWD=\\[REDACTED\\]", out))
  expect_true(grepl("token=\\[REDACTED\\]", out))
  expect_true(nchar(out) <= 163L)
  expect_true(endsWith(out, "..."))
})

test_that("format_auth_audit emits structured single-line audit record without CRLF injection", {
  ts <- as.POSIXct("2026-12-09 00:00:00", tz = "UTC")
  line <- arocAuth:::format_auth_audit(
    outcome = "success",
    user = "jdoe\ninjected=true",
    app = "flag_inp_dash",
    role = "standard",
    hospitals = 3L,
    ts = ts
  )
  expect_false(grepl("[\r\n]", line))
  expect_equal(
    line,
    "[arocAuth] AUDIT ts=2026-12-09T00:00:00Z event=auth_success app=flag_inp_dash user=jdoe injected=true role=standard hospitals=3"
  )

  denied <- arocAuth:::format_auth_audit(
    outcome = "denied",
    user = "jdoe",
    app = "flag_inr_dash",
    reason = "No matching UserTypeIds found",
    ts = ts
  )
  expect_true(grepl("event=auth_denied", denied, fixed = TRUE))
  expect_true(grepl("user=jdoe", denied, fixed = TRUE))
  expect_true(grepl('reason="No matching UserTypeIds found"', denied, fixed = TRUE))
})

test_that("delete_token uses parameterized SQL and logs redacted error message on DB failure", {
  captured_stmt <- NULL
  captured_params <- NULL
  msgs <- character()
  with_mocked_bindings(
    dbExecute = function(conn, statement, params = NULL, ...) {
      captured_stmt <<- statement
      captured_params <<- params
      stop("SQL error near @TokenToDelete = N'secret-guid_dXNlcg==' with PWD=MyPass99")
    },
    .package = "pool",
    {
      withCallingHandlers(
        delete_token("secret-guid_dXNlcg==", list()),
        message = function(m) {
          msgs <<- c(msgs, conditionMessage(m))
          invokeRestart("muffleMessage")
        }
      )
    }
  )
  expect_equal(captured_stmt, "EXEC [dbo].[_sp_DeleteShinyToken] @TokenToDelete = ?")
  expect_equal(captured_params, list("secret-guid_dXNlcg=="))
  expect_false(grepl("secret-guid_dXNlcg", captured_stmt, fixed = TRUE))
  expect_length(msgs, 1L)
  expect_true(grepl("Token deletion failed:", msgs[1], fixed = TRUE))
  expect_false(grepl("secret-guid_dXNlcg", msgs[1], fixed = TRUE))
  expect_false(grepl("MyPass99", msgs[1], fixed = TRUE))
  expect_true(grepl("\\[REDACTED\\]", msgs[1]))
})

test_that("lookup_datavis_token matches 0/1/2 trailing '=' padding and returns only the single matching row", {
  tokens_tbl <- dplyr::tibble(
    DataVisTokenId = 1:3,
    Token = c("guid1_userA", "guid2_userB=", "guid3_userC=="),
    UserName = c("userA", "userB", "userC"),
    CreatedDate = rep("2026-12-09", 3),
    JsonData = c('{"a":1}', '{"a":2}', '{"a":3}')
  )
  con <- structure(list(), class = "mock_tok_con", tokens = tokens_tbl)
  tbl.mock_tok_con <- function(src, from, ...) attr(src, "tokens")
  .S3method("tbl", "mock_tok_con", tbl.mock_tok_con)

  # Match stored '==' when query stripped trailing '='
  res_c <- arocAuth:::lookup_datavis_token("guid3_userC", con)
  expect_equal(nrow(res_c), 1L)
  expect_equal(res_c$UserName, "userC")
  expect_equal(res_c$Token, "guid3_userC==")
  expect_equal(names(res_c), c("Token", "UserName", "JsonData"))

  # Match stored '=' when query kept '='
  res_b <- arocAuth:::lookup_datavis_token("guid2_userB=", con)
  expect_equal(nrow(res_b), 1L)
  expect_equal(res_b$UserName, "userB")

  # Match stored without '='
  res_a <- arocAuth:::lookup_datavis_token("guid1_userA", con)
  expect_equal(nrow(res_a), 1L)
  expect_equal(res_a$UserName, "userA")

  # Non-matching / SQLi-like / empty inputs return 0 rows
  expect_equal(nrow(arocAuth:::lookup_datavis_token("' OR 1=1 --", con)), 0L)
  expect_equal(nrow(arocAuth:::lookup_datavis_token("", con)), 0L)
  expect_equal(nrow(arocAuth:::lookup_datavis_token("===", con)), 0L)
})
