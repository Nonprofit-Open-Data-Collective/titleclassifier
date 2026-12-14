# network-ceo-figures.R: the diagrams of the "CEOs in networks" article.
# Writes vignettes/articles/figures/network-*.svg. Style follows the
# meta-organizational forms deck: circle = organization, purple = where
# decisions sit, solid line = control, dashed = a looser tie.
#
#   Rscript data-raw/figures/network-ceo-figures.R

OUT <- "vignettes/articles/figures"; dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
col <- c(filer = "#5E4FC8", system = "#0072B2", affiliate = "#D55E00", none = "#7A7A7A")
lab <- c(filer = "filer CEO", system = "system executive", affiliate = "affiliate or unit head", none = "other")
pill <- c(filer = "filer CEO", system = "system", affiliate = "affiliate", none = "other")
esc <- function(x) gsub("&", "&amp;", gsub("<", "&lt;", x, fixed = TRUE), fixed = TRUE)
txt <- function(x, y, s, size = 13, anchor = "start", weight = "normal", fill = "#222", style = "normal")
  sprintf('<text x="%g" y="%g" font-size="%g" text-anchor="%s" font-weight="%s" font-style="%s" fill="%s">%s</text>', x, y, size, anchor, weight, style, fill, esc(s))
org <- function(x, y, r, name, locus = FALSE, sub = NULL) c(
  sprintf('<circle cx="%g" cy="%g" r="%g" fill="%s" stroke="%s" stroke-width="1.6"/>', x, y, r,
          if (locus) "#D3CEF5" else "#E4E2DD", if (locus) "#5E4FC8" else "#6B6B6B"),
  # a decision locus (drawn with arrows below it) is labeled at its left
  if (locus) txt(x - r - 12, y + 1, name, 13, "end", "bold") else txt(x, y + r + 17, name, 13, "middle", "bold"),
  if (!is.null(sub)) { if (locus) txt(x - r - 12, y + 18, sub, 11.5, "end", fill = "#666") else txt(x, y + r + 33, sub, 11.5, "middle", fill = "#666") })
arrow <- function(x1, y1, x2, y2, dashed = FALSE, colr = "#5E4FC8")
  sprintf('<line x1="%g" y1="%g" x2="%g" y2="%g" stroke="%s" stroke-width="1.8" %s marker-end="url(#ah)"/>', x1, y1, x2, y2,
          colr, if (dashed) 'stroke-dasharray="5,4"' else "")
link <- function(x1, y1, x2, y2) sprintf('<line x1="%g" y1="%g" x2="%g" y2="%g" stroke="#9A9A9A" stroke-width="1.2" stroke-dasharray="2,3"/>', x1, y1, x2, y2)
# a filing card: title, then rows of (tag, person, detail)
card <- function(x, y, w, title, rows) {
  h <- 34 + 40 * nrow(rows)
  out <- c(sprintf('<rect x="%g" y="%g" width="%g" height="%g" rx="7" fill="#FFFFFF" stroke="#BDBDBD"/>', x, y, w, h),
           txt(x + 12, y + 22, title, 12.5, weight = "bold", fill = "#444"))
  for (i in seq_len(nrow(rows))) {
    yy <- y + 34 + 40 * (i - 1); tg <- rows$tag[i]
    out <- c(out,
      sprintf('<rect x="%g" y="%g" width="86" height="20" rx="10" fill="%s"/>', x + 12, yy + 2, col[[tg]]),
      txt(x + 55, yy + 16, pill[[tg]], 11, "middle", "bold", "#FFFFFF"),
      txt(x + 108, yy + 15, rows$who[i], 12.5, weight = if (rows$ceo[i]) "bold" else "normal"),
      txt(x + 108, yy + 31, rows$detail[i], 11, fill = "#666"))
  }
  out
}
rw <- function(tag, who, detail, ceo = FALSE) data.frame(tag = tag, who = who, detail = detail, ceo = ceo, stringsAsFactors = FALSE)
legend <- function(x, y) {
  out <- character(); xx <- x
  for (k in c("filer", "system", "affiliate")) {
    out <- c(out, sprintf('<rect x="%g" y="%g" width="14" height="14" rx="7" fill="%s"/>', xx, y - 11, col[[k]]), txt(xx + 20, y, lab[[k]], 12))
    xx <- xx + 20 + 7 * nchar(lab[[k]]) + 26
  }
  c(out, txt(xx + 6, y, "Bold name = the filing's CEO (ceo = Y).", 12, fill = "#444"))
}
svg <- function(file, w, h, body, title) {
  writeLines(c(sprintf('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %d %d" width="100%%" role="img" aria-label="%s" font-family="Helvetica, Arial, sans-serif">', w, h, esc(title)),
               '<defs><marker id="ah" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="7" markerHeight="7" orient="auto-start-reverse"><path d="M0,0 L10,5 L0,10 z" fill="#5E4FC8"/></marker></defs>',
               body, "</svg>"), file.path(OUT, file))
}

# 1. A health system: one person, two tags
b <- c(org(300, 80, 34, "Health system", TRUE, "parent: controls the hospitals"),
       arrow(278, 108, 168, 262), arrow(300, 114, 300, 258), arrow(322, 108, 432, 262),
       org(150, 292, 28, "Hospital A", sub = "files its own 990"), org(300, 292, 28, "Hospital B"), org(450, 292, 28, "Hospital C"),
       link(336, 80, 570, 80),
       card(570, 20, 370, "Health system's Form 990, Part VII", rbind(
         rw("filer", "Pat Lee, President & CEO", "$0 here, $1.8M related pay: still the filer CEO", TRUE),
         rw("affiliate", "SVP - CEO, Hospital A", "heads a subsidiary: OFFICER, not CEO"),
         rw("affiliate", "SVP - CEO, Hospital B", "heads a subsidiary: OFFICER, not CEO"),
         rw("none", "Chief Financial Officer", "a function chief: OFFICER"))),
       link(150, 355, 150, 370),
       card(20, 370, 340, "Hospital A's Form 990, Part VII", rbind(
         rw("filer", "Kim Diaz, President, Hospital A", "50 h/wk, paid here: the filer CEO", TRUE),
         rw("system", "Pat Lee, Director", "the system CEO, 2 h/wk, related pay: DUAL"),
         rw("system", "System CFO, Treasurer", "the system CFO: OFFICER"),
         rw("none", "Board Chair", "BOARD, CHAIR"))),
       link(450, 355, 520, 370),
       card(380, 370, 360, "Hospital C's Form 990: no local head listed", rbind(
         rw("filer", "Pat Lee, President", "the only executive listed: CEO, paid by the system", TRUE),
         rw("none", "Trustees", "BOARD"))),
       legend(20, 600))
svg("network-health-system.svg", 960, 615, b, "A health system: the parent's CEO is the filer CEO on the parent's return and on a hospital's return with no local head, and a system executive where the hospital has its own head")

# 2. A federation: chapters chartered by a national office
b <- c(org(470, 70, 32, "National office", TRUE, "charters the chapters"),
       arrow(448, 96, 232, 222), arrow(470, 104, 470, 218), arrow(492, 96, 708, 222),
       org(220, 250, 26, "Chapter 1", sub = "paid local staff"), org(470, 250, 26, "Chapter 2", sub = "volunteer-run"),
       org(720, 250, 26, "Chapter 3", sub = "run by national staff"),
       card(20, 318, 300, "Chapter 1's Form 990", rbind(
         rw("filer", "Executive Director", "paid, full time: CEO", TRUE),
         rw("system", "National President", "listed as a director: DUAL"),
         rw("none", "Chapter Chair", "BOARD, CHAIR"))),
       card(330, 318, 290, "Chapter 2's Form 990-EZ", rbind(
         rw("none", "President", "unpaid, 2 h/wk: BOARD, CHAIR"),
         rw("none", "Treasurer", "BOARD, TREASURER"))),
       txt(475, 456, "No executive: no CEO.", 12, "middle", style = "italic", fill = "#555"),
       card(630, 318, 310, "Chapter 3's Form 990", rbind(
         rw("filer", "Regional Director", "national staff, no local head: CEO", TRUE),
         rw("none", "Chapter Chair", "BOARD, CHAIR"))),
       legend(20, 505))
svg("network-federation.svg", 960, 520, b, "A federation: a chapter's own head is its CEO; a national officer is a system executive, and the filer CEO only when no local head is listed")

# 3. One organization, several sites; and co-executive directors
b <- c(sprintf('<ellipse cx="215" cy="120" rx="170" ry="78" fill="#F4F2FB" stroke="#5E4FC8" stroke-dasharray="5,4"/>'),
       txt(215, 30, "One organization, one Form 990", 13, "middle", "bold"),
       org(120, 125, 22, "North site"), org(215, 125, 22, "South site"), org(310, 125, 22, "West site"),
       card(20, 230, 400, "Part VII", rbind(
         rw("filer", "Executive Director", "runs the whole organization: CEO", TRUE),
         rw("affiliate", "Executive Director, North site", "a site of this organization: MANAGER"),
         rw("affiliate", "Executive Director, South site", "MANAGER"),
         rw("none", "Director of Finance", "MANAGER"))),
       org(700, 115, 40, "Theater company", TRUE, "two leaders share the top job"),
       card(500, 230, 440, "Part VII", rbind(
         rw("filer", "Co-Executive Director", "ceo = Y, ceo_note = co", TRUE),
         rw("filer", "Co-Executive Director", "ceo = Y, ceo_note = co", TRUE),
         rw("none", "Board President", "BOARD, CHAIR"))),
       legend(20, 462))
svg("network-sites.svg", 960, 478, b, "Site heads inside one organization are affiliate heads (no separate organization); titled co-executive directors are both CEOs")
cat("wrote", list.files(OUT, "^network-.*svg$"), "\n")
