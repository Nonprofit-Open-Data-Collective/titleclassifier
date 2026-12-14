# ceo_rerank(): the CEO ranker as a second pass over the low band (F-060)
skip_if_not_installed("xgboost")

person <- function(object.id, person.id, title, comp = 0, hours = 0, trustee = 0, officer = 0, yr = 2020)
  data.frame(object.id = object.id, person.id = person.id, EMP_ID = person.id, ein = "E1", taxyr = yr,
             title.raw = title, title.standard = title, emp.level = "", board.role = "",
             tot.comp = comp, tot.hours = hours, formtype = "990",
             dtk.indiv.trustee.x = trustee, dtk.inst.trustee.x = 0, dtk.officer.x = officer,
             dtk.key.empl.x = 0, dtk.high.comp.x = 0, stringsAsFactors = FALSE)
d <- rbind(
  # A: step 09 named no one, rated low; a paid full-time executive director is there
  person("A", "a1", "EXECUTIVE DIRECTOR", comp = 95000, hours = 40, officer = 1),
  person("A", "a2", "BOARD CHAIR", hours = 2, trustee = 1, officer = 1),
  person("A", "a3", "TREASURER", hours = 1, trustee = 1, officer = 1),
  # B: rated high; never touched
  person("B", "b1", "PRESIDENT", comp = 120000, hours = 40, officer = 1, yr = 2021),
  person("B", "b2", "DIRECTOR", hours = 1, trustee = 1, yr = 2021))
d$role.final <- ifelse(d$person.id == "b1", "CEO", ifelse(d$trustee > 0 | d$dtk.indiv.trustee.x > 0, "BOARD", "OFFICER"))
d$role.primary <- TRUE
d$role.ceo <- ifelse(d$person.id == "b1", "designated", NA)
d$org.leadership <- ifelse(d$object.id == "A", "board_governed", "designated")
d$org.ceo.confidence <- ifelse(d$object.id == "A", "low", "high")
d$org.ceo.review <- ifelse(d$object.id == "A", "paid people but no CEO found", NA)

test_that("the features match the shipped model's feature names", {
  f <- ceo_rank_features(d)
  expect_equal(nrow(f$X), nrow(f$keys))
  m <- titleclassifier:::.ceo_ranker()
  skip_if(is.null(m), "the shipped ranker is not installed")
  expect_true(all(colnames(f$X) %in% m$features))
})

test_that("only low-band filings are re-ranked; rows keep their order", {
  y <- ceo_rerank(d)
  expect_equal(nrow(y), nrow(d)); expect_identical(y$person.id, d$person.id)
  expect_true(all(is.na(y$ceo.rank.score[y$object.id == "B"])))
  expect_identical(y$role.final[y$object.id == "B"], d$role.final[d$object.id == "B"])
  expect_true(all(y$ceo.rank.score[y$object.id == "A"] >= 0 & y$ceo.rank.score[y$object.id == "A"] <= 1))
  expect_equal(unique(y$org.ceo.confidence[y$object.id == "A"]), "low")
})

test_that("a paid full-time executive director in a low filing is named CEO", {
  y <- ceo_rerank(d)
  expect_equal(y$role.final[y$person.id == "a1"], "CEO")
  expect_equal(y$role.ceo[y$person.id == "a1"], "ranker")
  expect_match(unique(y$org.ceo.review[y$object.id == "A"]), "re-ranked by the CEO model")
  expect_equal(unique(y$org.leadership[y$object.id == "A"]), "ranker")
})

test_that("missing columns are an error", {
  expect_error(ceo_rank_features(d[, setdiff(names(d), "org.ceo.confidence")]), "missing columns")
})
