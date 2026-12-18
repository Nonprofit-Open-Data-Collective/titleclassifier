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

test_that("a paid full-time executive director in a low filing is named CEO, in either mode", {
  for (m in c("swap", "replace")) {
    y <- ceo_rerank(d, mode = m)
    expect_equal(y$role.final[y$person.id == "a1"], "CEO")
    expect_equal(y$role.ceo[y$person.id == "a1"], "ranker")
    expect_match(unique(y$org.ceo.review[y$object.id == "A"]), "re-ranked by the CEO model")
    expect_equal(unique(y$org.leadership[y$object.id == "A"]), "ranker")
  }
})

test_that("swap is the default mode", {
  expect_equal(eval(formals(ceo_rerank)$mode)[1], "swap")
})

test_that("swap mode keeps step 09's CEO count", {
  # C: low band, step 09 named the treasurer; the paid executive director is there
  c3 <- rbind(
    person("C", "c1", "EXECUTIVE DIRECTOR", comp = 90000, hours = 40, officer = 1, yr = 2022),
    person("C", "c2", "TREASURER", hours = 1, trustee = 1, officer = 1, yr = 2022))
  c3$role.final <- c("OFFICER", "CEO"); c3$role.primary <- TRUE; c3$role.ceo <- c(NA, "model")
  c3$org.leadership <- "model"; c3$org.ceo.confidence <- "low"; c3$org.ceo.review <- NA
  e <- rbind(d, c3)
  y <- ceo_rerank(e, mode = "swap")
  expect_equal(sum(y$role.final[y$object.id == "C"] == "CEO"), 1)
  expect_equal(y$role.final[y$person.id == "c1"], "CEO")
  # with no step 09 CEO, a CEO is added only above t_add
  expect_false(any(ceo_rerank(e, mode = "swap", t_add = 1.01)$role.final[e$object.id == "A"] %in% "CEO"))
  expect_error(ceo_rerank(e, mode = "other"))
})

test_that("t_keep lets swap mode drop step 09's second CEO; the default keeps it", {
  # D: low band, step 09 named two CEOs: the paid executive director and an unpaid secretary
  d4 <- rbind(
    person("D", "d1", "EXECUTIVE DIRECTOR", comp = 90000, hours = 40, officer = 1, yr = 2023),
    person("D", "d2", "SECRETARY", hours = 1, trustee = 1, officer = 1, yr = 2023))
  d4$role.final <- "CEO"; d4$role.primary <- TRUE; d4$role.ceo <- "co-ceo"
  d4$org.leadership <- "designated"; d4$org.ceo.confidence <- "low"; d4$org.ceo.review <- NA
  e <- rbind(d, d4)
  n_ceo <- function(y) sum(y$role.final[y$object.id == "D"] == "CEO")
  expect_equal(n_ceo(ceo_rerank(e, mode = "swap")), 2)
  y <- ceo_rerank(e, mode = "swap", t_keep = 1.01)
  expect_equal(n_ceo(y), 1)
  expect_equal(y$role.final[y$person.id == "d1"], "CEO")
})

test_that("a dropped CEO who becomes BOARD gets a board office; a new CEO holds none", {
  c3 <- rbind(
    person("C", "c1", "EXECUTIVE DIRECTOR", comp = 90000, hours = 40, officer = 1, yr = 2022),
    person("C", "c2", "TREASURER", hours = 1, trustee = 1, officer = 1, yr = 2022))
  c3$role.final <- c("OFFICER", "CEO"); c3$role.primary <- TRUE; c3$role.ceo <- c(NA, "model")
  c3$org.leadership <- "model"; c3$org.ceo.confidence <- "low"; c3$org.ceo.review <- NA
  e <- rbind(d, c3)
  e$role.board <- ifelse(e$role.final == "BOARD", "MEMBER", NA)
  y <- ceo_rerank(e, mode = "swap")
  expect_true(is.na(y$role.board[y$person.id == "c1"]))
  expect_false(any(is.na(y$role.board[y$role.final %in% "BOARD"])))
  if (y$role.final[y$person.id == "c2"] == "BOARD") expect_equal(y$role.board[y$person.id == "c2"], "TREASURER")
  bo <- titleclassifier:::.board_office
  expect_equal(bo(c("", NA, "VICE CHAIR", ""), c("PRESIDENT", "SECRETARY/TREASURER", "X", "IMMEDIATE PAST PRESIDENT")),
               c("CHAIR", "SECRETARY TREASURER", "VICE CHAIR", "MEMBER"))
})

test_that("missing columns are an error", {
  expect_error(ceo_rank_features(d[, setdiff(names(d), "org.ceo.confidence")]), "missing columns")
})
