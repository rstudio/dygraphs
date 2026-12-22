context("plugins")

test_that("dyUnzoom Rd title is concise and distinct from description", {
  rd_path <- system.file("man", "dyUnzoom.Rd", package = "dygraphs")
  rd <- if (nzchar(rd_path)) {
    tools::parse_Rd(rd_path)
  } else {
    tools::Rd_db("dygraphs")[["dyUnzoom.Rd"]]
  }

  tags <- vapply(rd, function(x) paste0(attr(x, "Rd_tag"), collapse = ""), "")
  extract_text <- function(tag) {
    text <- paste(unlist(rd[tags == tag]), collapse = "")
    gsub("^ | $", "", gsub("\\s+", " ", text))
  }

  title <- extract_text("\\title")
  description <- extract_text("\\description")

  expect_true(nzchar(title))
  expect_true(nzchar(description))
  expect_false(identical(title, description))
  expect_lt(nchar(title), 80L)
})
