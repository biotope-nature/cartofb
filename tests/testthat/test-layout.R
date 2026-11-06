library(testthat)

test_that(".ofb_layouts contains a well-formed a3-landscape layout", {
  expect_true("a3-landscape" %in% names(.ofb_layouts))

  l <- .ofb_layouts$`a3-landscape`
  expected_blocks <- c(
    "page", "main_map", "locator_map", "title", "title_geo",
    "legend", "metadata", "project",
    "logo_slot_1", "logo_slot_2", "logo_slot_12", "logo_slot_3", "logo_slot_4",
    "logo_slot_34", "logo_slot_5"
  )
  expect_setequal(names(l), expected_blocks)

  for (block in l) {
    expect_named(block, c("x", "y", "width", "height"))
    expect_true(all(block["width"] > 0, block["height"] > 0))
  }
})

test_that("validate_ofb_guidelines passes when all mandatory fields are provided", {
  result <- validate_ofb_guidelines(
    list(
      main_map = 1,
      title = "t",
      sources = c(a = "b"),
      metadata = list(date = "x", project = "p", crs = 2154),
      branding = list(main = "logo.png"),
      title_geo = "geo",
      locator_map = FALSE
    ),
    verbose = 0
  )

  expect_true(all(result$mandatory$status == "explicit"))
  expect_true(all(result$optional$status == "explicit"))
})

test_that("validate_ofb_guidelines reports implicit/warning status for missing optional fields", {
  result <- validate_ofb_guidelines(
    list(main_map = 1, title = "t", sources = c(a = "b")),
    verbose = 0
  )

  expect_equal(nrow(result$mandatory), 7)
  expect_equal(nrow(result$optional), 3)

  # Mandatory fields without a fallback must be explicit, others implicit
  # (the font depends on the session state and is checked separately)
  mandatory <- result$mandatory[result$mandatory$name != "font", ]
  provided_mandatory <- mandatory[mandatory$name %in% c("main_map", "title", "sources"), ]
  expect_true(all(provided_mandatory$status == "explicit"))

  missing_mandatory <- mandatory[!mandatory$name %in% c("main_map", "title", "sources"), ]
  expect_true(all(missing_mandatory$status == "implicit"))

  # title_geo has no imputation -> "warning"; the others are imputed
  title_geo_row <- result$optional[result$optional$name == "title_geo", ]
  expect_equal(title_geo_row$status, "warning")

  imputed_rows <- result$optional[result$optional$name != "title_geo", ]
  expect_true(all(imputed_rows$status == "implicit"))
})

font_status <- function() {
  result <- validate_ofb_guidelines(
    list(main_map = 1, title = "t", sources = c(a = "b")),
    verbose = 0
  )
  result$mandatory$status[result$mandatory$name == "font"]
}

test_that("validate_ofb_guidelines accepts a loaded Marianne font, whatever the showtext state", {
  # showtext is activated at export time (`save_ofb_map()`), not checked here
  showtext::showtext_auto(FALSE)

  expect_equal(font_status(), "explicit")
})

test_that("validate_ofb_guidelines warns, without aborting, when Marianne is not registered", {
  local_mocked_bindings(
    font_families = function() c("sans", "serif"),
    .package = "sysfonts"
  )

  expect_equal(font_status(), "warning")
  expect_message(
    validate_ofb_guidelines(
      list(main_map = 1, title = "t", sources = c(a = "b")),
      verbose = 1
    ),
    "load_Marianne_font"
  )
})

test_that("validate_ofb_guidelines aborts when a blocking mandatory field is missing", {
  expect_error(
    validate_ofb_guidelines(list(title = "t", sources = c(a = "b")), verbose = 0)
  )
  expect_error(
    validate_ofb_guidelines(list(main_map = 1, sources = c(a = "b")), verbose = 0)
  )
  expect_error(
    validate_ofb_guidelines(list(main_map = 1, title = "t"), verbose = 0)
  )
})

test_that("resolve_logo_slots applies defaults and overrides", {
  expect_equal(resolve_logo_slots(NULL), c(maker = 1, partner = 2, main = 34))
  expect_equal(
    resolve_logo_slots(c(main = 5)),
    c(maker = 1, partner = 2, main = 5)
  )
  expect_equal(
    resolve_logo_slots(c(main = 3, partner = 4)),
    c(maker = 1, partner = 4, main = 3)
  )
  expect_equal(
    resolve_logo_slots(c(maker = 12, partner = 5)),
    c(maker = 12, partner = 5, main = 34)
  )
})

test_that("resolve_logo_slots rejects invalid slots", {
  expect_error(resolve_logo_slots(c(main = 6)))
  expect_error(resolve_logo_slots(c(foo = 1)))
  expect_error(resolve_logo_slots(c(main = 1, maker = 1)))
  # 12 occupies slots 1 and 2
  expect_error(resolve_logo_slots(c(maker = 12)))
  expect_error(resolve_logo_slots(c(maker = 12, partner = 1)))
  # 34 occupies slots 3 and 4
  expect_error(resolve_logo_slots(c(maker = 3)))
  expect_error(resolve_logo_slots(c(maker = 34, partner = 4, main = 5)))
})

test_that("plot_ofb_layout draws one rectangle per block and rejects unknown layouts", {
  p <- plot_ofb_layout()
  expect_s3_class(p, "ggplot")
  expect_equal(nrow(p$data), length(.ofb_layouts$`a3-landscape`))
  expect_error(plot_ofb_layout("unknown"))
})

test_that("titles do not overlap logo_slot_5", {
  l <- .ofb_layouts$`a3-landscape`
  for (block in c("title", "title_geo")) {
    expect_lt(l[[block]]["x"] + l[[block]]["width"], l$logo_slot_5["x"])
  }
})
