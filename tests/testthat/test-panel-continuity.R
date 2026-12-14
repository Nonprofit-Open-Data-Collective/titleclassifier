# ceo_panel_continuity(): confidence from neighboring years (F-055)
mk <- function(yr, obj, people, ceo, band) data.frame(
  object.id = obj, person.id = people, EMP_ID = people, ein = "E1", taxyr = yr,
  role.final = ifelse(people %in% ceo, "CEO", "BOARD"),
  org.ceo.confidence = band, org.ceo.review = ifelse(band == "high", NA, "why"),
  stringsAsFactors = FALSE)

test_that("a low pick that a neighboring year confirms moves to medium", {
  x <- rbind(mk(2020, "a", c("P1", "P2"), "P1", "high"),
             mk(2021, "b", c("P1", "P2"), "P1", "low"))
  y <- ceo_panel_continuity(x)
  expect_equal(unique(y$org.ceo.confidence[y$object.id == "b"]), "medium")
  expect_match(unique(y$org.ceo.review[y$object.id == "b"]), "confirmed")
  expect_equal(unique(y$org.ceo.neighbor[y$object.id == "b"]), "P1")
  expect_equal(unique(y$org.ceo.confidence[y$object.id == "a"]), "high")
})

test_that("a neighboring year's CEO listed but not named sends the filing to review", {
  x <- rbind(mk(2020, "a", c("P1", "P2"), "P1", "high"),
             mk(2022, "b", c("P1", "P2"), "P2", "medium"))
  y <- ceo_panel_continuity(x)
  expect_equal(unique(y$org.ceo.confidence[y$object.id == "b"]), "low")
  expect_match(unique(y$org.ceo.review[y$object.id == "b"]), "listed but not named")
  # outside the window: nothing changes
  z <- ceo_panel_continuity(x, window = 1)
  expect_equal(unique(z$org.ceo.confidence[z$object.id == "b"]), "medium")
  expect_true(all(is.na(z$org.ceo.neighbor)))
})

test_that("picks never change, and missing columns are an error", {
  x <- rbind(mk(2020, "a", c("P1", "P2"), "P1", "high"),
             mk(2021, "b", c("P1", "P2"), "P2", "high"))
  expect_identical(ceo_panel_continuity(x)$role.final, x$role.final)
  expect_error(ceo_panel_continuity(x[, -3]), "missing columns")
})
