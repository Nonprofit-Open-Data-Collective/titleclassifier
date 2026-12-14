# Step 09: resolve_roles() on small, hand-built filings with known answers.

person <- function(object.id, person.id, title.standard, emp.level = "", board.role = "",
                   comp = 0, hours = 0, trustee = 0, officer = 0, key = 0,
                   formtype = "990", title.raw = title.standard, interim = 0)
  data.frame(object.id = object.id, person.id = person.id, title.raw = title.raw,
             title.standard = title.standard, emp.level = emp.level, board.role = board.role,
             tot.comp = comp, tot.hours = hours, formtype = formtype,
             dtk.indiv.trustee.x = trustee, dtk.inst.trustee.x = 0, dtk.officer.x = officer,
             dtk.key.empl.x = key, dtk.high.comp.x = 0, interim.x = interim,
             stringsAsFactors = FALSE)

d <- rbind(
  # A: a paid executive director, and a volunteer board
  person("A", "a1", "EXECUTIVE DIRECTOR", "CEO", comp = 90000, hours = 40, officer = 1),
  person("A", "a2", "BOARD PRESIDENT", board.role = "CHAIR", hours = 2, trustee = 1, officer = 1),
  person("A", "a3", "VICE PRESIDENT", "OFFICER", hours = 1, trustee = 1, title.raw = "VICE PRESIDENT"),
  person("A", "a4", "BOARD MEMBER", board.role = "MEMBER", hours = 1, trustee = 1),
  # B: no CEO title; a paid full-time president with the officer box runs it
  person("B", "b1", "BOARD PRESIDENT", board.role = "CHAIR", comp = 120000, hours = 40, officer = 1,
         title.raw = "PRESIDENT"),
  person("B", "b2", "BOARD TREASURER", board.role = "TREASURER", hours = 1, trustee = 1),
  # C: one person, split into two titles: counted once
  person("C", "c1", "CEO", "CEO", comp = 150000, hours = 50, officer = 1, title.raw = "PRESIDENT/CEO"),
  person("C", "c1", "BOARD PRESIDENT", board.role = "CHAIR", comp = 150000, hours = 50, officer = 1,
         title.raw = "PRESIDENT/CEO"),
  person("C", "c2", "DOCTOR", "PROFESSIONAL", comp = 300000, hours = 40, key = 1),
  # D: only token pay to a board member: no CEO
  person("D", "d1", "BOARD SECRETARY", board.role = "SECRETARY", comp = 600, hours = 2, trustee = 1, officer = 1),
  person("D", "d2", "BOARD MEMBER", board.role = "MEMBER", hours = 1, trustee = 1),
  # E: a 990-EZ with an unpaid executive director and an unpaid vice president
  person("E", "e1", "EXECUTIVE DIRECTOR", "CEO", hours = 20, formtype = "990EZ"),
  person("E", "e2", "VICE PRESIDENT", "OFFICER", hours = 2, formtype = "990EZ")
)
# these tests pin the rules; the 990-EZ model is tested below
r  <- resolve_roles(d, use_model = FALSE)
pr <- r[r$role.primary, ]
role <- function(id) pr$role.final[pr$person.id == id]
f <- function(obj) unique(r$org.leadership[r$object.id == obj])

test_that("resolve_roles adds its columns and keeps every row in order", {
  expect_equal(nrow(r), nrow(d))
  expect_identical(r$title.standard, d$title.standard)
  for (v in c("role.position", "role.final", "role.board", "role.ceo",
              "role.source", "role.primary", "org.leadership"))
    expect_true(v %in% names(r), info = v)
})

test_that("a CEO title with an officer position is the designated CEO", {
  expect_equal(role("a1"), "CEO")
  expect_equal(pr$role.ceo[pr$person.id == "a1"], "designated")
  expect_equal(f("A"), "designated")
})

test_that("the volunteer board keeps its board roles, and VICE PRESIDENT is read as vice chair", {
  expect_equal(role("a2"), "BOARD"); expect_equal(pr$role.board[pr$person.id == "a2"], "CHAIR")
  expect_equal(role("a3"), "BOARD"); expect_equal(pr$role.board[pr$person.id == "a3"], "VICE CHAIR")
  expect_equal(role("a4"), "BOARD"); expect_equal(pr$role.board[pr$person.id == "a4"], "MEMBER")
})

test_that("a paid full-time president with no CEO title is the imputed CEO", {
  expect_equal(role("b1"), "CEO")
  expect_equal(pr$role.ceo[pr$person.id == "b1"], "imputed")
  expect_equal(f("B"), "imputed")
  expect_equal(role("b2"), "BOARD")
})

test_that("a person split into two titles is one person with one role", {
  expect_equal(sum(r$person.id == "c1"), 2)
  expect_equal(sum(r$role.primary[r$person.id == "c1"]), 1)
  expect_equal(unique(r$role.final[r$person.id == "c1"]), "CEO")
  expect_equal(role("c2"), "PROFESSIONAL")
})

test_that("token pay does not make a CEO: the filing is board-governed", {
  expect_false(any(pr$role.final[pr$object.id == "D"] == "CEO"))
  expect_equal(f("D"), "board_governed")
})

test_that("on a 990-EZ, an unpaid executive director is the CEO and an unpaid VP is board", {
  expect_equal(role("e1"), "CEO")
  expect_equal(role("e2"), "BOARD")
  expect_equal(f("E"), "designated")
})

test_that("a president paid a stipend for a few hours a week is a board chair (F-023)", {
  f <- rbind(
    person("F", "f1", "BOARD PRESIDENT", board.role = "CHAIR", comp = 13550, hours = 3, officer = 1,
           title.raw = "PRESIDENT"),
    person("F", "f2", "EXECUTIVE DIRECTOR", "CEO", comp = 80000, hours = 40, officer = 1))
  rf <- resolve_roles(f, use_model = FALSE)
  expect_equal(rf$role.final[rf$person.id == "f1"], "BOARD")
  expect_equal(rf$role.board[rf$person.id == "f1"], "CHAIR")
  expect_equal(rf$role.final[rf$person.id == "f2"], "CEO")
})

test_that("on a 990-EZ, a board title paid a small fee for a few hours is a board seat", {
  f <- rbind(
    person("G", "g1", "BOARD MEMBER", board.role = "MEMBER", comp = 600, hours = 2, formtype = "990EZ",
           title.raw = "DIRECTOR"),
    person("G", "g2", "BOARD TREASURER", board.role = "TREASURER", comp = 40000, hours = 30, formtype = "990EZ",
           title.raw = "TREASURER"))
  rf <- resolve_roles(f, use_model = FALSE)
  expect_equal(rf$role.final[rf$person.id == "g1"], "BOARD")
  expect_equal(rf$role.board[rf$person.id == "g1"], "MEMBER")
  # a real paid job stays staff-side
  expect_false(rf$role.final[rf$person.id == "g2"] == "BOARD")
})

test_that("the role model features never read the checkboxes", {
  base <- person("H", "h1", "BOARD PRESIDENT", board.role = "CHAIR", comp = 50000, hours = 40, officer = 1)
  boxed <- base; boxed$dtk.indiv.trustee.x <- 1; boxed$dtk.key.empl.x <- 1
  expect_identical(role_model_features(base), role_model_features(boxed))
})

test_that("990-EZ filings use the role model when xgboost is installed", {
  skip_if_not_installed("xgboost")
  ez <- rbind(
    person("M", "m1", "EXECUTIVE DIRECTOR", "CEO", comp = 85000, hours = 40, formtype = "990EZ"),
    person("M", "m2", "BOARD PRESIDENT", board.role = "CHAIR", hours = 2, formtype = "990EZ", title.raw = "PRESIDENT"),
    person("M", "m3", "BOARD MEMBER", board.role = "MEMBER", hours = 1, formtype = "990EZ", title.raw = "DIRECTOR"))
  full <- person("F990", "f1", "EXECUTIVE DIRECTOR", "CEO", comp = 85000, hours = 40, officer = 1)
  r2 <- resolve_roles(rbind(ez, full))
  expect_true(all(r2$role.method[r2$formtype == "990EZ"] == "model"))
  expect_true(all(r2$role.method[r2$formtype == "990"] == "rules"))
  expect_true(all(r2$role.final %in% c("BOARD", "CEO", "OFFICER", "MANAGER", "PROFESSIONAL", "STAFF")))
  expect_equal(r2$role.final[r2$person.id == "m1"], "CEO")
  expect_equal(r2$role.final[r2$person.id == "m3"], "BOARD")
  expect_equal(unique(r2$org.leadership[r2$object.id == "M"]), "designated")
  # with the model off, the rules decide everywhere
  r3 <- resolve_roles(rbind(ez, full), use_model = FALSE)
  expect_true(all(r3$role.method == "rules"))
})

test_that("an assistant treasurer on the board holds a seat, not the treasurer's office (F-030)", {
  a <- rbind(person("G", "g1", "BOARD TREASURER", board.role = "TREASURER", hours = 2, trustee = 1, officer = 1),
             person("G", "g2", "ASSISTANT TREASURER", "STAFF", hours = 1, trustee = 1, officer = 1,
                    title.raw = "ASSISTANT TREASURER"))
  ra <- resolve_roles(a, use_model = FALSE)
  ra <- ra[ra$role.primary, ]
  expect_equal(ra$role.final, c("BOARD", "BOARD"))
  expect_equal(ra$role.board[ra$person.id == "g1"], "TREASURER")
  expect_equal(ra$role.board[ra$person.id == "g2"], "MEMBER")
})

# F-032: rules checked against the 2019-2023 CEO / board labels
pr_of <- function(x) { r <- resolve_roles(x, use_model = FALSE); r[r$role.primary, ] }

test_that("a past president or president-elect holds a seat; a dated change keeps the office (F-032)", {
  h <- rbind(person("H", "h1", "BOARD PRESIDENT", board.role = "CHAIR", hours = 2, trustee = 1, officer = 1),
             person("H", "h2", "BOARD PRESIDENT", board.role = "CHAIR", hours = 2, trustee = 1, title.raw = "PAST PRESIDENT"),
             person("H", "h3", "BOARD PRESIDENT", board.role = "CHAIR", hours = 2, trustee = 1, title.raw = "PRESIDENT ELECT"),
             person("H", "h4", "BOARD TREASURER", board.role = "TREASURER", hours = 2, trustee = 1, title.raw = "TREASURER THRU 6/2021"))
  h$former.x <- c(0, 1, 0, 1); h$future.x <- c(0, 0, 1, 0); h$date.x <- c(0, 0, 0, 1)
  ph <- pr_of(h)
  expect_equal(ph$role.board[match(c("h1", "h2", "h3", "h4"), ph$person.id)], c("CHAIR", "MEMBER", "MEMBER", "TREASURER"))
})

test_that("an uncoded title naming another body's officer is a plain seat (F-032)", {
  s <- rbind(person("S", "s1", NA, hours = 1, trustee = 1, title.raw = "SGA PRESIDENT"),
             person("S", "s2", "VICE PRESIDENT", "OFFICER", hours = 1, trustee = 1, title.raw = "VICE PRESIDENT"))
  ps <- pr_of(s)
  expect_equal(ps$role.board[match(c("s1", "s2"), ps$person.id)], c("MEMBER", "VICE CHAIR"))
})

test_that("pay for a seat held an hour a week does not make a treasurer the CEO (F-032)", {
  t <- rbind(person("T", "t1", "BOARD TREASURER", board.role = "TREASURER", comp = 79000, hours = 1, trustee = 1, officer = 1),
             person("T", "t2", "BOARD PRESIDENT", board.role = "CHAIR", hours = 2, trustee = 1, officer = 1))
  pt <- pr_of(t)
  expect_false(any(pt$role.final == "CEO"))
  expect_equal(unique(pt$org.leadership), "board_governed")
})

test_that("an unpaid full-time leader with the officer box is the CEO when no one else is (F-032)", {
  u <- rbind(person("U", "u1", "BOARD PRESIDENT", board.role = "CHAIR", hours = 50, trustee = 1, officer = 1),
             person("U", "u2", "BOARD MEMBER", board.role = "MEMBER", hours = 2, trustee = 1),
             person("U", "u3", "STAFF", "STAFF", comp = 30000, hours = 40, key = 1))
  pu <- pr_of(u)
  expect_equal(pu$role.final[pu$person.id == "u1"], "CEO")
  expect_equal(pu$role.ceo[pu$person.id == "u1"], "imputed")
})

test_that("an uncoded title that starts with an office keeps it (F-032)", {
  w <- person("W", "w1", NA, hours = 1, trustee = 1, officer = 1, title.raw = "TREASURER AND TRUSTREE")
  expect_equal(pr_of(w)$role.board, "TREASURER")
})

test_that("a secretary-treasurer keeps the combined office (F-032)", {
  st <- rbind(person("ST", "st1", "BOARD SECRETARY TREASURER", board.role = "SECRETARY TREASURER", hours = 2, trustee = 1, officer = 1),
              person("ST", "st2", "BOARD SECRETARY", board.role = "SECRETARY", hours = 2, trustee = 1, officer = 1,
                     title.raw = "SECRETARY / TREASURER"),
              person("ST", "st2", "BOARD TREASURER", board.role = "TREASURER", hours = 2, trustee = 1, officer = 1,
                     title.raw = "SECRETARY / TREASURER"))
  ps <- pr_of(st)
  expect_equal(ps$role.board[match(c("st1", "st2"), ps$person.id)], c("SECRETARY TREASURER", "SECRETARY TREASURER"))
})

test_that("the part-time leadership flags describe the filing (F-043)", {
  pf <- function(df, v) unique(resolve_roles(df, use_model = FALSE)[[v]])
  # A: full-time paid ED, volunteer board: nothing part-time but the board
  expect_false(pf(d[d$object.id == "A", ], "org.ceo.parttime"))
  expect_true(pf(d[d$object.id == "A", ], "org.board.parttime"))
  # a part-time ED paid less than a full-time program director
  q <- rbind(person("Q", "q1", "EXECUTIVE DIRECTOR", "CEO", comp = 20000, hours = 20, officer = 1),
             person("Q", "q2", "PROGRAM DIRECTOR", "MANAGER", comp = 45000, hours = 40, key = 1),
             person("Q", "q3", "BOARD PRESIDENT", board.role = "CHAIR", hours = 2, trustee = 1))
  expect_true(pf(q, "org.ceo.parttime"))
  expect_true(pf(q, "org.leader.parttime"))
  # an all-volunteer group whose president is part-time, and a treasurer who
  # works 30 hours: the board is not part-time
  v <- rbind(person("V", "v1", "BOARD PRESIDENT", board.role = "CHAIR", hours = 10, trustee = 1, officer = 1),
             person("V", "v2", "BOARD TREASURER", board.role = "TREASURER", hours = 30, trustee = 1, officer = 1),
             person("V", "v3", "BOARD MEMBER", board.role = "MEMBER", hours = 1, trustee = 1),
             person("V", "v4", "BOARD MEMBER", board.role = "MEMBER", hours = 1, trustee = 1))
  expect_true(pf(v, "org.volunteer"))
  expect_true(pf(v, "org.leader.parttime"))
  expect_false(pf(v, "org.board.parttime"))
})

test_that("network position flags member filings for review (F-050)", {
  pf <- function(df, v) unique(resolve_roles(df, use_model = FALSE)[[v]])
  a <- d[d$object.id == "A", ]
  expect_true(is.na(pf(a, "org.network.review")))
  a$network.role <- "member";    expect_true(pf(a, "org.network.review"))
  a$network.role <- "apex";      expect_false(pf(a, "org.network.review"))
  a$network.role <- "none";      expect_false(pf(a, "org.network.review"))
  # roles do not change
  b <- d[d$object.id == "A", ]; b$network.role <- "intermediate"
  expect_equal(resolve_roles(b, use_model = FALSE)$role.final, resolve_roles(d[d$object.id == "A", ], use_model = FALSE)$role.final)
})

test_that("the CEO pick carries a confidence band, and review round-trips (F-051)", {
  r <- resolve_roles(d, use_model = FALSE)
  expect_true(all(r$org.ceo.confidence %in% c("high", "medium", "low")))
  expect_true(all(is.na(r$org.ceo.review[r$org.ceo.confidence == "high"])))
  expect_true(all(!is.na(r$org.ceo.review[r$org.ceo.confidence != "high"])))
  q <- ceo_review_queue(r, bands = c("high", "medium", "low"))
  expect_equal(nrow(q), length(unique(r$object.id)))
  expect_match(q$case[1], "person_id \\| name")
  expect_match(ceo_review_prompt(), "object.id,ceo_person_ids")
  # name someone else as CEO of filing A
  a <- r[r$object.id == "A" & r$role.primary, ]
  other <- setdiff(a$person.id, a$person.id[a$role.final == "CEO"])[1]
  rv <- apply_ceo_review(r, data.frame(object.id = "A", ceo_person_ids = other, note = "test"))
  ra <- rv[rv$object.id == "A", ]
  expect_equal(unique(ra$person.id[ra$role.final == "CEO"]), other)
  expect_true(all(ra$org.ceo.confidence == "reviewed"))
  expect_warning(apply_ceo_review(r, data.frame(object.id = "A", ceo_person_ids = "nobody")), "skipped")
  # NONE removes every CEO
  rn <- apply_ceo_review(r, data.frame(object.id = "A", ceo_person_ids = "NONE"))
  expect_false(any(rn$role.final[rn$object.id == "A"] == "CEO"))
})
