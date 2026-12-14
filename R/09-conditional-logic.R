#Step 9: Conditional Logic

# 09-conditional-logic.R

#' @title
#' conditional logic function
#'
#' @description
#' Step 09. Resolves each person's role from the filer's own Part VII
#' checkboxes, their pay and hours, and the title, instead of the title alone.
#' This settles the titles whose meaning depends on context: a paid PRESIDENT
#' who runs the organization versus a volunteer board president, a VICE
#' PRESIDENT on the board versus on staff, a DIRECTOR who is a board member
#' versus a department head. It also finds the chief executive when no title
#' names one. See [resolve_roles()] for the rules and the columns added.
#'
#' @export
#' @param comp.data The output of `categorize_titles()`.
conditional_logic <- function(comp.data)
{
  df <- resolve_roles( comp.data )
  cat( "[OK] conditional logic step complete\n" )
  return(df)
}


#' @title
#' resolve roles from checkboxes, pay, and title
#'
#' @description
#' Adds role columns to the output of `categorize_titles()`. The rules were
#' developed and checked against a hand-labeled sample in
#' `synthid/dev` (06_role_cascade_prototype.R, 10_role_passes.R). They work in
#' three layers:
#'
#' 1. **Position**, per row: the filer's checkboxes come first. The title and
#'    pay are used when a paid executive title outranks a missing officer box,
#'    and on 990-EZ returns, which have no checkboxes.
#'    - The trustee box means `board`.
#'    - The officer box means `officer`.
#'    - Both boxes mean `board_officer` (a working board).
#'    - The key-employee and highly-compensated boxes mean `staff`.
#' 2. **Person.** A person whose entry was split into several titles gets one
#'    position, the most senior of their rows. `role.primary` marks one row
#'    per person, so counts of people don't double up.
#' 3. **Leadership**, per filing:
#'    - A person with a CEO-level title in an officer position is the
#'      `designated` CEO (`co-ceo` when there are several, `interim` when
#'      flagged so).
#'    - Otherwise, the highest-paid plausible leader is `imputed`: a paid
#'      person with the officer box or a leadership title. A paid board chair
#'      who ticks the trustee box and works under 25 hours a week doesn't count.
#'    - If no paid person qualifies, an unpaid president, chair or other
#'      leader working 35+ hours a week with the officer box is the
#'      `imputed` CEO, when exactly one person fits.
#'    - Otherwise the filing is `board_governed` and no CEO is named.
#'    - **The CEO thesaurus** ([ceo.thesaurus]) then applies to the
#'      organization types of [org_type_levels()] ([org_types()]). A title
#'      that runs that kind of organization (a post adjutant, a club's
#'      general manager, a union's business manager) is the `thesaurus` CEO.
#'      It is named when the filing has no CEO, when its CEO was only
#'      imputed, or when its CEO's title is one the entry outranks. A
#'      stipend title (a lodge secretary) is never imputed.
#'
#' **Never imputed from pay:** physicians, nurses and other clinicians,
#' medical directors, counsel, academics, IT, HR / marketing and development
#' staff, whose titles name no chief-executive job (F-048). A finance or
#' operations title is imputed only when no other candidate exists.
#'
#' **Optional network flag.** When `comp.data` has a `network.x` column (1
#' for a filing whose organization belongs to a Schedule R network, 0 for
#' one that does not), the best-paid full-time president of a filing with
#' `network.x = 0` and no designated CEO is the imputed CEO (F-047). Inside
#' a network a president often heads a unit under the system CEO, so the
#' rule is not used there, nor when the column is absent.
#'
#' **Optional network position.** A `network.role` column gives the
#' filing's place in its network, as networked990's constellations define
#' it: `apex`, `intermediate`, `member`, `peer`, or `singleton` (`none` is
#' read as `singleton`). It sets `org.network.review`. When `network.x` is
#' absent, it also sets the network flag: `singleton` is 0, any other role
#' is 1. No roles change because of it. On the 2022-23 lab filings, CEO picks
#' in member and intermediate filings lost about three times as much as the
#' rest (95 against 32 per 100 filings; `48-networked990-pilot.R`, F-050).
#'
#' A past president or president-elect (a FORMER or FUTURE status from step
#' 06, with no date) holds a board seat (MEMBER), not the office. An imputed
#' leader who reports hours must work at least 5 a week, unless they are a
#' president.
#'
#' A board title (president, secretary, treasurer...) held by someone who
#' works under 10 hours a week and is paid under $25,000 is a board seat, even
#' with the officer box. Such a person is a titular officer receiving a
#' stipend, not a paid executive. On a 990-EZ, which has no boxes, the same
#' holds for a board title paid a small fee.
#'
#' **990-EZ returns** have no checkboxes. For them, when the xgboost package is
#' installed, the role comes from a model trained on full-990 people with the
#' boxes hidden ([predict_roles()]): title, pay, hours and the filing's
#' make-up. Without xgboost, or with `use_model = FALSE`, the rules above
#' decide. `role.method` records which one.
#'
#' Scored against the 312-person labeled set of 2010-12 filings
#' (`data-raw/partvii-validation/09-gold-check.R`, `gold-check/gold-v2.csv`),
#' the rules agree with the label for 90.1% of full-990 people. On 750
#' filings of 2019-2023 labeled for their chief executive
#' (`data-raw/partvii-validation/ceo-sample/`), step 09 names the right one
#' for 88.1%; on 126 held-out filings of the thesaurus's organization types,
#' 81.7% (FINDINGS.md F-031 to F-034). On 990-EZ
#' people the model agrees for 92.5%, and the rules for 82.5%. On 23,931 people
#' from organizations that switch between the forms, labeled by their
#' full-990-year role, the model agrees for 95.0% and the rules for 92.0%.
#'
#' On the refinement lab's 2,501 round-1 filings of 2010-2024 (200
#' organizations; FINDINGS F-046 to F-053), step 09 names the right chief
#' executive for 84.8% (85.9% of staffed filings; 93.2% weighted to the
#' panel's population). `org.ceo.confidence` rates each pick: high picks are
#' right 98.1% of the time, medium 93.7%, low 67.1%. A former officer (FORMER
#' in the title, or the Part VII former box) who reports no hours is never
#' the CEO. These rules were tuned
#' on those labels.
#'
#' @return `comp.data` with these columns added (person-level values repeat on
#'   each of the person's rows):
#'   \describe{
#'     \item{role.position}{board, officer, board_officer, staff, or unknown}
#'     \item{role.final}{CEO, OFFICER, MANAGER, PROFESSIONAL, STAFF, or BOARD}
#'     \item{role.board}{for BOARD: CHAIR, VICE CHAIR, SECRETARY TREASURER, SECRETARY, TREASURER, or MEMBER}
#'     \item{role.ceo}{for CEO: designated, co-ceo, interim, imputed, thesaurus, model, or parent (a subsidiary run by the parent's head)}
#'     \item{role.source}{what settled the position: checkbox, title+pay, or title}
#'     \item{role.method}{rules, or model (990-EZ, xgboost installed)}
#'     \item{role.primary}{TRUE on one row per person}
#'     \item{org.leadership}{per filing: designated, thesaurus, imputed, model, parent, board_governed, or no_paid}
#'     \item{org.type}{per filing: the organization type of [org_types()], or NA}
#'     \item{org.type.source}{where `org.type` came from: supplied, codes, inferred, or none}
#'     \item{org.ceo.parttime}{per filing: a CEO works under 35 hours a week
#'       and is not the top-paid person (every CEO, when there are several)}
#'     \item{org.volunteer}{per filing: the listed staff are mostly unpaid and
#'       most board seats work under 20 hours a week}
#'     \item{org.leader.parttime}{per filing: `org.ceo.parttime`, or the top
#'       position (the CEO, else the board chair) works under 35 hours in a
#'       volunteer organization}
#'     \item{org.network.review}{per filing: TRUE when `network.role` is
#'       member or intermediate, so the CEO pick deserves less trust (a
#'       system executive and a local head are easily confused); FALSE for
#'       another role; NA without `network.role`}
#'     \item{org.ceo.confidence}{per filing: high, medium or low trust in the
#'       CEO pick (F-051). High: one person holds a CEO title and is the best
#'       paid (98% right on the round-1 labels). Medium: a CEO title not best
#'       paid outside a network, a clear pay-based pick outside a network, or
#'       no paid people (89-95%). Low: everything else (41-79%), including
#'       every network member when `network.role` is given. A CEO-level
#'       title marked as changing during the year (a date, partial year,
#'       outgoing, incoming or interim), held by the CEO or a paid person,
#'       lowers the band one step (F-053). See
#'       [ceo_review_queue()]}
#'     \item{org.ceo.review}{per filing: why the band is not high, NA when it is}
#'     \item{org.board.parttime}{per filing: no board seat other than the CEO
#'       works over 20 hours a week}
#'   }
#'
#'   The four flags describe the filing; they do not change any role (F-043).
#'   Hours are this organization's, and unreported hours count as 0.
#'
#'   With `diagnostics = TRUE`, also the intermediate CEO evidence, per person
#'   (for the refinement lab, `data-dev/refinement-lab/`):
#'   \describe{
#'     \item{diag.desig}{holds a CEO title in a non-board position}
#'     \item{diag.chair_pattern}{a trustee president working under 25 hours}
#'     \item{diag.elig}{could be imputed CEO from pay (paid, leader, not a stipend)}
#'     \item{diag.rule7}{an unpaid full-time leader candidate (labeling rule 7)}
#'     \item{diag.th_ceo, diag.th_not, diag.th_out}{the CEO thesaurus: a "ceo"
#'       title for the organization type, a "not_ceo" stipend title, and the
#'       titles the entry outranks}
#'     \item{diag.th_pick, diag.th_apply}{the thesaurus pick, and (per filing,
#'       repeated on each person) whether the
#'       thesaurus overrode the filing's CEO}
#'     \item{diag.rules_role}{the role the rules give, before the 990-EZ model}
#'     \item{diag.p_BOARD ... diag.p_STAFF}{the no-checkbox role model's class
#'       probabilities, for every row, on any form (NA without xgboost)}
#'   }
#'
#' @export
#' @param comp.data The output of `categorize_titles()`.
#' @param use_model Use the no-checkbox role model for 990-EZ filings when
#'   xgboost is installed (default `TRUE`).
#' @param diagnostics Add the `diag.*` columns (default `FALSE`). The roles
#'   themselves do not change.
resolve_roles <- function( comp.data, use_model = TRUE, diagnostics = FALSE )
{
  d <- data.table::as.data.table( comp.data )
  d[ , .row := .I ]

  num  <- function(x) { x <- suppressWarnings( as.numeric(x) ); x[ is.na(x) ] <- 0; x }
  box  <- function(x) ! is.na(x) & suppressWarnings( as.numeric(x) ) %in% 1
  chr  <- function(x) { x <- as.character(x); x[ is.na(x) ] <- ""; x }

  title  <- toupper( paste( chr(d$title.raw), chr(d$title.standard) ) )
  level  <- chr( d$emp.level )
  brole  <- chr( d$board.role )
  comp   <- num( d$tot.comp )
  hrs    <- num( d$tot.hours )
  paid   <- comp > 0
  cb_tru <- box( d$dtk.indiv.trustee.x ) | box( d$dtk.inst.trustee.x )
  cb_off <- box( d$dtk.officer.x )
  cb_key <- box( d$dtk.key.empl.x ) | box( d$dtk.high.comp.x )
  # 990-EZ returns have no position checkboxes (the columns hold 0, not NA)
  boxes  <- ! toupper( chr( d$formtype ) ) %in% c( "990EZ", "990-EZ" )

  exec_title  <- level %in% c( "CEO", "OFFICER" )
  board_title <- nzchar( brole )
  pres_chair  <- brole == "CHAIR" |
                 ( grepl( "PRESIDENT|CHAIR", title ) & ! grepl( "VICE", title ) )
  lead_title  <- level %in% c( "CEO", "OFFICER", "MANAGER" ) |
                 grepl( "\\bCEO\\b|CHIEF|EXECUTIVE|PRESIDENT|\\bDIRECTOR\\b|MANAGER|ADMINISTRATOR|SUPERINTENDENT|PRINCIPAL|\\bDEAN\\b|\\bHEAD\\b|OFFICER", title )
  # never-CEO families (F-048): specialist jobs that are often the best paid
  # in a filing but are never its chief executive (0 of 1,326 labeled paid
  # people). They are never imputed CEO from pay. Finance and operations
  # titles are CEO about 2% of the time, always when no one else could be: they
  # are imputed only when no other candidate exists. A title with a
  # chief-executive word ("President & CEO, MD") is not in a family.
  ceo_word    <- grepl( "\\bCEO\\b|CHIEF EXECUTIVE|PRESIDENT|EXECUTIVE DIRECTOR|ADMINISTRATOR|HEAD OF SCHOOL|SUPERINTENDENT|GENERAL MANAGER|MANAGING DIRECTOR",
                        gsub( "VICE[- ]?PRESIDENT|\\bVP\\b|\\bSVP\\b|\\bEVP\\b", " ", title ) )
  # the families read the filer's own title, as measured (47-never-ceo-families.R):
  # the crosswalk can rewrite a title into a family ("FUND MANAGER" -> DEVELOPMENT)
  raw_title   <- toupper( chr( d$title.raw ) )
  never_fam   <- ! ceo_word & grepl( never_ceo_pattern(), raw_title )
  finops_fam  <- ! ceo_word & ! never_fam &
                 grepl( "\\bCFO\\b|CHIEF FINANCIAL|FINANCE|FINANCIAL OFFICER|CONTROLLER|COMPTROLLER|\\bCOO\\b|CHIEF OPERATING|OPERATIONS", raw_title ) &
                 ! grepl( "TREASURER|SECRETARY", raw_title )
  # a paid full-time president outside a network (F-047): used only when the
  # input says which filings belong to a network (network.x, 1 or 0; from
  # Schedule R), since inside one a "president" often heads a unit
  pres_only   <- grepl( "\\bPRES(IDENT)?\\b", title ) &
                 ! grepl( "VICE|\\bVP\\b|PAST|FORMER|\\bEX\\b|ELECT|ASST|ASSISTANT|MEDICAL STAFF|AUXILIARY|GUILD", title )
  nrole       <- if( is.null( d$network.role ) ) rep( NA_character_, nrow(d) ) else tolower( trimws( chr( d$network.role ) ) )
  nrole[ nrole == "none" ] <- "singleton"
  nrole[ ! nrole %in% c( "apex", "intermediate", "member", "peer", "singleton" ) ] <- NA_character_
  network     <- if( ! is.null( d$network.x ) ) suppressWarnings( as.numeric( d$network.x ) ) else
                 data.table::fifelse( is.na( nrole ), NA_real_, as.numeric( nrole != "singleton" ) )

  # pay from related organizations (Schedule J column C), for rule 2 below
  rltd_comp   <- if( is.null( d$dtk.comp.rltd ) ) rep( 0, nrow(d) ) else num( d$dtk.comp.rltd )
  head_title  <- grepl( "\\bCEO\\b|CHIEF EXECUTIVE|PRESIDENT|\\bPRES\\b|EXECUTIVE DIRECTOR|ADMINISTRATOR|MANAGING DIRECTOR|GENERAL MANAGER",
                        gsub( "VICE[- ]?PRESIDENT|\\bVP\\b|\\bSVP\\b|\\bEVP\\b", " ", raw_title ) ) &
                 ! grepl( "PAST|FORMER|ELECT|ASST|ASSISTANT", raw_title )

  # ---- 1. position, per row ----------------------------------------------------
  position <- data.table::fcase(
    exec_title & paid & ! cb_tru,       "officer",
    exec_title & paid &   cb_tru,       "board_officer",
    cb_off &   cb_tru,                  "board_officer",
    cb_off & ! cb_tru,                  "officer",
    ! cb_off & cb_tru,                  "board",
    cb_key,                             "staff",
    board_title & ! paid,               "board",
    paid,                               "staff",
    ! boxes & level == "OFFICER",       "board",      # unpaid VP, deputy... on a 990-EZ
    default = "unknown" )
  source <- data.table::fcase(
    exec_title & paid,                  "title+pay",
    cb_off | cb_tru | cb_key,           "checkbox",
    default = "title" )

  # a flag column the input lacks reads as unset
  bx <- function(v) if( is.null( d[[v]] ) ) rep( FALSE, nrow(d) ) else box( d[[v]] )
  d[ , `:=`( .pos = position, .src = source, .comp = comp, .hrs = hrs, .paid = paid,
             .cb_tru = cb_tru, .cb_off = cb_off, .ceo_t = level == "CEO",
             .exec = exec_title, .board_t = board_title, .pres = pres_chair,
             .lead = lead_title, .level = level, .brole = brole,
             .interim = box( d$interim.x ), .boxes = boxes,
             .never = never_fam, .finops = finops_fam, .ceo_word = ceo_word, .pres_only = pres_only,
             .network = network, .nrole = nrole, .rc = rltd_comp, .head_t = head_title,
             # transition evidence (F-053): a former officer (FORMER in the title
             # or the Part VII former box), and a CEO-level title marked as
             # changing during the year (a date, partial year, outgoing,
             # incoming or interim)
             .fmr = bx( "former.x" ) | bx( "dtk.former.x" ),
             .tmark = ceo_word & ( bx( "date.x" ) | bx( "partial.x" ) | bx( "outgoing.x" ) |
                                   bx( "future.x" ) | bx( "interim.x" ) ) ) ]

  # ---- 2. one position per person ----------------------------------------------
  rank <- c( officer = 1L, board_officer = 2L, board = 3L, staff = 4L, unknown = 5L )
  d[ , .rank := rank[ .pos ] ]
  d[ , `:=`( .pmin = min(.rank),
             .primary = seq_len(.N) == which.min(.rank) ),
     by = .( object.id, person.id ) ]
  d[ , role.position := names(rank)[ .pmin ] ]
  # the CEO thesaurus (F-033): chief-executive titles by organization type.
  # A "ceo" entry marks a holder who runs that kind of organization (an
  # adjutant, a club's general manager); a "not_ceo" entry a holder who never
  # does on stipend-level pay (a lodge secretary, a post treasurer)
  ot <- org_types( comp.data )
  d[ ot, on = "object.id", .otype := i.org.type ]
  d[ , .v7 := toupper( chr( if( is.null( d$title.v7 ) ) d$title.raw else d$title.v7 ) ) ]
  # the title before step 07's C-suite fixes: replace_ceo() rewrites a paid
  # CHANCELLOR to CEO, so an entry that outranks CHANCELLOR (a university
  # president) also sees the title as filed, when paid at least as much
  d[ , .v6 := toupper( chr( if( is.null( d$title.v6 ) ) d$.v7 else d$title.v6 ) ) ]
  d[ , `:=`( .th_ceo = FALSE, .th_not = FALSE, .th_out = NA_character_ ) ]
  thes <- get_ceo_thesaurus()
  if( ! is.null( thes ) && nrow( thes ) && any( ! is.na( d$.otype ) ) )
    for( i in seq_len( nrow( thes ) ) )
    {
      hit <- d$.otype %in% thes$org_type[i] & grepl( thes$title_pattern[i], d$.v7, perl = TRUE )
      if( ! any( hit ) ) next
      mp <- thes$min_pay[i]; if( is.na(mp) ) mp <- 0
      mh <- thes$min_hours[i]; if( is.na(mh) ) mh <- 0
      if( thes$effect[i] == "ceo" ) {
        # unreported hours (0) do not rule a paid holder out
        ok <- hit & d$.comp >= mp & ( d$.hrs >= mh | ( d$.hrs == 0 & d$.comp > 0 ) | mh == 0 )
        d[ ok, `:=`( .th_ceo = TRUE, .th_out = thes$outranks[i] ) ]
      } else {
        # for not_ceo, min_hours bounds a stipend: a holder working that much
        # (a full-time post secretary-treasurer) is not ruled out
        d[ hit & d$.comp < mp & ( mh == 0 | d$.hrs < mh ), .th_not := TRUE ]
      }
    }

  # person-level signals, from any of their rows
  d[ , `:=`( .p_paid = any(.paid), .p_comp = max(.comp), .p_hrs = max(.hrs),
             .p_ceo_t = any(.ceo_t), .p_exec = any(.exec), .p_board_t = any(.board_t),
             .p_lead = any(.lead), .p_off = any(.cb_off), .p_tru = any(.cb_tru),
             .p_pres = any(.pres), .p_interim = any(.interim),
             .p_th_ceo = any(.th_ceo), .p_th_not = any(.th_not) & ! any(.th_ceo),
             .p_th_out = .th_out[ .th_ceo ][1], .p_titles = paste( unique(.v7), collapse = " | " ),
             .p_never = any(.never) & ! any(.ceo_word), .p_finops = any(.finops) & ! any(.ceo_word) & ! any(.never),
             .p_pres_only = any(.pres_only),
             .p_fmr0 = any(.fmr) & max(.hrs) == 0,
             .p_rc = max(.rc), .p_head_t = any(.head_t) & ! any(.fmr),
             .p_tmark = any(.tmark) | ( any(.fmr & .ceo_word) & max(.hrs) > 0 ),
             .p_titles6 = paste( unique(.v6), collapse = " | " ) ),
     by = .( object.id, person.id ) ]

  # ---- 3. leadership, per filing (on one row per person) -----------------------
  p <- d[ .primary == TRUE ]
  # an unpaid executive director with no checkbox is still the executive
  # director: only a board-only position rules a CEO title out
  # a former officer who reports no hours this year is listed for pay or a
  # past role and is never the CEO (F-053: 59 of 65 such picks were wrong)
  p[ , .desig := .p_ceo_t & role.position %in% c( "officer", "board_officer", "unknown" ) & ! .p_th_not & ! .p_fmr0 ]
  # a trustee president working under 25 hours chairs the board, unless they
  # are the filing's best paid at $100k or more: a salaried president
  # who reports board hours (F-049)
  p[ , .top_pay := .p_comp >= 100000 & .p_comp == max( .p_comp ), by = object.id ]
  p[ , .chair_pattern := .p_tru & .p_hrs < 25 & .p_pres & ! .top_pay ]
  # an imputed leader must do more than token work: 15+ hours a week or $25k+,
  # and, when hours are reported, at least 5 a week: pay for a seat held an
  # hour a week is a stipend or comes from a related organization (F-032).
  # A thesaurus "not_ceo" title is never imputed (F-033)
  p[ , .elig := .p_paid & ! .chair_pattern & ( .p_off | .p_lead ) & ! .p_th_not &
                ( .p_hrs >= 15 | .p_comp >= 25000 ) & ( .p_hrs >= 5 | .p_hrs == 0 | .p_pres ) ]
  # never-CEO families are never imputed; finance and operations only when
  # no one else is eligible (F-048)
  p[ , .elig := .elig & ! .p_never & ! .p_fmr0 ]
  p[ , .elig := .elig & ( ! .p_finops | ! any( .elig & ! .p_finops ) ), by = object.id ]
  # outside a network (network.x = 0), the best-paid full-time president is
  # the one imputed (F-047)
  p[ , .pres_ft := .elig & .p_pres_only & .p_hrs >= 35 & .network %in% 0 ]
  p[ , .elig := .elig & ( .pres_ft | ! any( .pres_ft ) ), by = object.id ]
  p[ , `:=`( .n_desig = sum(.desig), .any_paid = any(.p_paid),
             .best = if( any(.elig) ) max( .p_comp[.elig] ) else NA_real_ ),
     by = object.id ]
  p[ , role.ceo := data.table::fcase(
          .desig & .p_interim,                            "interim",
          .desig & .n_desig >= 2,                         "co-ceo",
          .desig,                                         "designated",
          .n_desig == 0 & .elig & .p_comp == .best,       "imputed",
          default = NA_character_ ) ]
  # a tie for top pay among imputed leaders: keep the first person
  p[ role.ceo %in% "imputed", .k := seq_len(.N), by = object.id ]
  p[ role.ceo %in% "imputed" & .k > 1, role.ceo := NA_character_ ]
  # an unpaid full-time leader (labeling guide rule 7): when no one else is the
  # CEO, an unpaid president, chair or other leader working 35+ hours a week
  # with the officer box runs the organization (F-032)
  p[ , .no_ceo := ! any( ! is.na( role.ceo ) ), by = object.id ]
  p[ , .rule7 := .no_ceo & .boxes & ! .p_paid & .p_hrs >= 35 & .p_off & ( .p_lead | .p_pres ) ]
  # only one clear leader: when several candidates tie for the most hours (a
  # student group whose officers all report 50), no one is imputed
  if( any( p$.rule7 ) )
    p[ .rule7 == TRUE, .k7 := .p_hrs == max( .p_hrs ) & sum( .p_hrs == max( .p_hrs ) ) == 1, by = object.id ]
  else p[ , .k7 := FALSE ]
  p[ .rule7 & .k7 %in% TRUE, role.ceo := "imputed" ]
  # the CEO thesaurus (F-033): the best-paid holder of a "ceo" title for the
  # organization's type is the CEO when the filing has none, when its CEO was
  # only inferred from pay, or when the CEO's title is one the entry outranks
  # (a university president over a chancellor)
  th_apply <- function( pick, ceo, out, titles, titles6, comp )
  {
    k <- which( pick ); cur <- which( ! is.na( ceo ) )
    if( ! length( k ) || k %in% cur ) return( FALSE )
    if( ! length( cur ) || all( ceo[cur] %in% c( "imputed", "model" ) ) ) return( TRUE )
    o <- out[k]
    if( is.na( o ) || ! nzchar( o ) ) return( FALSE )
    if( any( grepl( o, titles[cur], perl = TRUE ) ) ) return( TRUE )
    # a title step 07 rewrote to CEO from pay (a paid CHANCELLOR): outranked
    # only by a holder paid at least as much, since the rewrite rests on pay
    hit6 <- cur[ grepl( o, titles6[cur], perl = TRUE ) ]
    length( hit6 ) > 0 && comp[k] >= max( comp[hit6] )
  }
  p[ , .th_ok := .p_th_ceo & ! .p_fmr0 ]
  p[ , .th_best := if( any( .th_ok ) ) max( .p_comp[ .th_ok ] ) else NA_real_, by = object.id ]
  p[ , .th_pick := .th_ok & .p_comp == .th_best ]
  p[ .th_pick == TRUE, .kt := seq_len(.N), by = object.id ]
  p[ .th_pick & .kt > 1, .th_pick := FALSE ]
  p[ , .th_apply := th_apply( .th_pick, role.ceo, .p_th_out, .p_titles, .p_titles6, .p_comp ), by = object.id ]
  p[ .th_apply & ! .th_pick, role.ceo := NA_character_ ]
  p[ .th_apply & .th_pick, role.ceo := "thesaurus" ]
  p[ , org.leadership := data.table::fcase(
          any( role.ceo %in% c( "designated", "co-ceo", "interim" ) ), "designated",
          any( role.ceo %in% "thesaurus" ),                             "thesaurus",
          any( role.ceo %in% "imputed" ),                               "imputed",
          .any_paid[1],                                                 "board_governed",
          default = "no_paid" ),
     by = object.id ]

  # ---- 4. final role and board role, per person ---------------------------------
  p[ , role.final := data.table::fcase(
          ! is.na(role.ceo),                                              "CEO",
          role.position == "board",                                       "BOARD",
          role.position == "board_officer" & ! ( .p_exec & .p_paid ),     "BOARD",
          role.position == "officer" & .p_board_t & ! .p_paid,            "BOARD",
          # a board title held a few hours a week for a stipend is a board
          # seat, not a paid officer (a titular president, F-023)
          role.position %in% c( "officer", "board_officer" ) & .p_board_t &
            .p_hrs < 10 & .p_comp < 25000,                                "BOARD",
          role.position %in% c( "officer", "board_officer" ),             "OFFICER",
          # the same on a 990-EZ, which has no boxes to say "board": a paid
          # board title with a few hours and a small fee is a board seat
          role.position == "staff" & ! .boxes & .p_board_t &
            .p_hrs < 10 & .p_comp < 25000,                                "BOARD",
          role.position == "unknown" & .p_board_t,                        "BOARD",
          role.position == "unknown" & .p_exec,                           "OFFICER",
          .level %in% c( "MANAGER", "PROFESSIONAL", "STAFF" ),            .level,
          default = "STAFF" ) ]
  p[ , role.method := "rules" ]
  if( diagnostics ) p[ , .diag_rules := role.final ]

  # ---- 5. 990-EZ: the no-checkbox role model (F-028, F-029) ----------------------
  # Without the boxes the rules miss most officers and over-call staff; the
  # model, trained on full-990 people with the boxes hidden, does better
  # (labeled 990-EZ people: 92.5% against 82.5%). It replaces role.final for
  # 990-EZ people when xgboost is installed.
  # with diagnostics, the model's probabilities for every row (one model call)
  probs <- if( diagnostics ) predict_roles( comp.data, prob = TRUE ) else NULL
  if( use_model && any( ! p$.boxes ) )
  {
    pred <- if( ! is.null( probs ) ) colnames( probs )[ max.col( probs, ties.method = "first" ) ] else predict_roles( comp.data )
    if( ! is.null(pred) )
    {
      d[ , .model := pred[ .row ] ]
      p[ d[ .primary == TRUE ], on = c( "object.id", "person.id" ), .model := i..model ]
      # a CEO the model names on a 990-EZ must work 20+ hours a week, unless the
      # title names the CEO; otherwise it is the role the rules give (F-032)
      p[ ! .boxes & .model %in% "CEO" & ! .desig & .p_hrs < 20 & .p_comp < 50000,
           .model := data.table::fifelse( role.final == "CEO",
                       data.table::fifelse( .level %in% c( "MANAGER", "PROFESSIONAL", "STAFF" ), .level,
                         data.table::fifelse( .p_board_t, "BOARD", "STAFF" ) ), role.final ) ]
      # nor is a former officer with no hours (F-053)
      p[ ! .boxes & .model %in% "CEO" & .p_fmr0, .model := role.final ]
      ez <- ! p$.boxes
      p[ , .rules_final := role.final ]
      p[ ez, `:=`( role.final = .model, role.method = "model" ) ]
      # a CEO named by the model keeps a designated or co-CEO label from its
      # title, and is "model" otherwise; anyone else is not a CEO
      p[ ez, role.ceo := data.table::fifelse( role.final == "CEO",
                                              data.table::fcoalesce( role.ceo, "model" ), NA_character_ ) ]
      p[ ez & role.ceo %in% "imputed", role.ceo := "model" ]
      # the thesaurus also outranks the model's own pick (F-033)
      p[ ez, .th_apply := th_apply( .th_pick, role.ceo, .p_th_out, .p_titles, .p_titles6, .p_comp ) | .th_apply, by = object.id ]
      p[ ez & .th_apply & ! .th_pick & role.final == "CEO" & ! role.ceo %in% c( "designated", "co-ceo", "interim" ),
         `:=`( role.final = data.table::fifelse( .rules_final == "CEO", "STAFF", .rules_final ), role.ceo = NA_character_ ) ]
      p[ ez & .th_apply & .th_pick, `:=`( role.final = "CEO", role.ceo = "thesaurus" ) ]
      p[ , org.leadership := data.table::fcase(
              any( role.ceo %in% c( "designated", "co-ceo", "interim" ) ), "designated",
              any( role.ceo %in% "thesaurus" ),                             "thesaurus",
              any( role.ceo %in% "imputed" ),                               "imputed",
              any( role.ceo %in% "model" ),                                 "model",
              .any_paid[1],                                                 "board_governed",
              default = "no_paid" ),
         by = object.id ]
    }
  }

  # ---- 5b. no local head: the parent's head is the CEO (network rule 2) -------------
  # A filing with no CEO whose president (CEO, executive director) is paid
  # $100k+ by related organizations is a subsidiary run by the parent's
  # executive: a holding company, foundation or residence with no staff of
  # its own. The best paid such person by related pay is its CEO (F-057:
  # 48 of 50 such picks right on the network labels, rounds 0 and 1)
  p[ , .no_ceo := ! any( role.final %in% "CEO" ), by = object.id ]
  p[ , .parent_c := .no_ceo & .p_head_t & .p_rc >= 100000 ]
  p[ , .parent_k := .parent_c & .p_rc == max( c( -1, .p_rc[ .parent_c ] ) ) & sum( .parent_c & .p_rc == max( c( -1, .p_rc[ .parent_c ] ) ) ) == 1,
     by = object.id ]
  p[ .parent_k == TRUE, `:=`( role.final = "CEO", role.ceo = "parent" ) ]
  p[ , org.leadership := if( any( role.ceo %in% "parent" ) ) "parent" else org.leadership, by = object.id ]

  # the board role: the crosswalk's, or read from the title for an employee
  # title that turned out to be a board seat (VICE PRESIDENT, SECRETARY, ...)
  brank <- c( CHAIR = 1L, `VICE CHAIR` = 2L, `SECRETARY TREASURER` = 3L, SECRETARY = 4L, TREASURER = 5L, MEMBER = 6L )
  # an assistant secretary or treasurer on the board holds a seat, not the
  # office: the board keeps one secretary and one treasurer
  asst_office <- chr( d$title.standard ) %in% c( "ASSISTANT SECRETARY", "ASSISTANT TREASURER" )
  # a past or elected-but-not-yet-serving officer (PAST PRESIDENT, PRESIDENT
  # ELECT) holds a seat, not the office: step 06 flags them FORMER or FUTURE.
  # A flag that came with a date marks a change during the year (CHAIR THRU
  # 6/20, TREASURER SINCE 3/21): that person did hold the office, so it stays
  flagnum <- function(x) if( is.null(x) ) rep( 0, nrow(d) ) else { x <- suppressWarnings( as.numeric(x) ); x[ is.na(x) ] <- 0; x }
  not_seated <- ( flagnum( d$former.x ) > 0 | flagnum( d$future.x ) > 0 ) & flagnum( d$date.x ) == 0
  # an employee title that turned out to be a board seat keeps its office
  # (VICE PRESIDENT, SECRETARY). The office is read from the standard title; an
  # uncoded title counts only when it starts with the office (TREASURER &
  # TRUSTREE), so one naming another body's officer (SGA PRESIDENT, CHAPTER
  # PRESIDENT, MEDICAL STAFF PRESIDENT) is a plain seat (F-032)
  std <- toupper( chr( d$title.standard ) )
  v7  <- toupper( chr( if( is.null( d$title.v7 ) ) d$title.raw else d$title.v7 ) )
  lead_office <- "^(VICE (PRESIDENT|CHAIR)|PRESIDENT|CHAIR|SECRETARY|TREASURER)\\b"
  fb  <- data.table::fifelse( nzchar( std ), std,
           data.table::fifelse( grepl( lead_office, v7 ) & ! grepl( "DESIGNEE|ALUMNI", v7 ), v7, "" ) )
  d[ , .brole_t := data.table::fcase(
          not_seated,                                       "MEMBER",
          nzchar(.brole),                                   .brole,
          asst_office,                                      "MEMBER",
          grepl( "OF MEDICAL STAFF", fb ),                  "MEMBER",
          grepl( "VICE (PRESIDENT|CHAIR)", fb ),            "VICE CHAIR",
          grepl( "PRESIDENT|CHAIR", fb ),                   "CHAIR",
          grepl( "SECRETARY.*TREASURER|TREASURER.*SECRETARY", fb ), "SECRETARY TREASURER",
          grepl( "SECRETARY", fb ),                         "SECRETARY",
          grepl( "TREASURER", fb ),                         "TREASURER",
          default = "MEMBER" ) ]
  # a person whose title was split into a secretary row and a treasurer row
  # holds the combined office
  pb <- d[ , .( role.board = if( all( c( "SECRETARY", "TREASURER" ) %in% .brole_t ) && min( brank[.brole_t] ) >= 3L )
                               "SECRETARY TREASURER" else names(brank)[ min( brank[.brole_t] ) ] ),
           by = .( object.id, person.id ) ]
  p <- merge( p, pb, by = c( "object.id", "person.id" ), all.x = TRUE )
  p[ role.final != "BOARD", role.board := NA_character_ ]

  # ---- 6. part-time leadership flags, per filing (F-043) --------------------------
  # Hours are this organization's (tot.hours; unreported hours count as 0).
  # A seat: a BOARD role or a trustee position. Staff: everyone else but the
  # top position, which is the CEO (the one working most hours), else the chair.
  p[ , .seat := role.final == "BOARD" | role.position %in% c( "board", "board_officer" ) ]
  p[ , .ceo := role.final == "CEO" ]
  pt <- p[ , {
    ci   <- which( .ceo )
    top  <- if( length(ci) ) ci[ which.max( .p_hrs[ci] ) ] else which( role.board %in% "CHAIR" )[1]
    # a CEO is part-time when they work under 35 hours and are not the top paid
    # person (paid, and paid at least as much as everyone else)
    top_paid <- function(i) .p_comp[i] > 0 && .p_comp[i] >= max( c( 0, .p_comp[-i] ) )
    ceo_pt <- length(ci) > 0 && all( vapply( ci, function(i) .p_hrs[i] < 35 && ! top_paid(i), TRUE ) )
    rest  <- if( is.na(top) ) seq_len(.N) else setdiff( seq_len(.N), top )
    staff <- setdiff( which( ! .seat ), top )
    seats <- which( .seat )
    unpaid_staff <- if( length(staff) ) mean( .p_comp[staff] == 0 ) > 0.5 else all( .p_comp[rest] == 0 )
    vol <- unpaid_staff && length(seats) > 0 && mean( .p_hrs[seats] < 20 ) > 0.5
    .( org.ceo.parttime    = ceo_pt,
       org.volunteer       = vol,
       org.leader.parttime = ceo_pt || ( vol && ! is.na(top) && .p_hrs[top] < 35 ),
       org.board.parttime  = ! any( .p_hrs[ .seat & ! .ceo ] > 20 ) )
  }, by = object.id ]

  # network position (F-050): a member or intermediate filing's CEO pick is
  # flagged for review
  nr <- d[ , .( org.network.review = { r <- .nrole[ ! is.na( .nrole ) ][1]
                                       if( is.na( r ) ) NA else r %in% c( "member", "intermediate" ) } ),
           by = object.id ]

  # ---- 7. confidence in the filing's CEO pick (F-051) ------------------------------
  # Bands from the round-1 labels (2,501 filings): high when one person holds
  # a CEO title and is the best paid (98% right); medium for a clear pick or a
  # filing with no paid people (89-95%); low for co-CEOs, pay-based picks in a
  # network or with a close second, paid staff with no CEO found, 990-EZ model
  # picks and network members (41-79%). Low-band filings are the ones
  # ceo_review_queue() sends for review.
  cf <- p[ , {
    ci   <- which( role.final == "CEO" )
    lead <- org.leadership[1]
    netw <- .network[1] %in% 1
    memb <- isTRUE( nr$org.network.review[ match( object.id[1], nr$object.id ) ] )
    topc <- max( c( 0, .p_comp ) )
    top  <- length(ci) > 0 && any( .p_comp[ci] >= topc & .p_comp[ci] > 0 )
    ft   <- length(ci) > 0 && any( .p_hrs[ci] >= 35 )
    sec  <- if( length(ci) == 1 && .p_comp[ci] > 0 )
              max( c( 0, .p_comp[ -ci ][ role.final[ -ci ] != "BOARD" ] ) ) / .p_comp[ci] else NA_real_
    band <- "low"; why <- NA_character_
    if( memb )                                           why <- "network member: system and local heads are easily confused"
    else if( lead == "designated" && length(ci) == 1 && top ) band <- "high"
    else if( lead == "designated" && length(ci) == 1 && ! netw ) { band <- "medium"; why <- "CEO title, not the best paid" }
    else if( lead == "designated" && length(ci) == 1 )   why <- "CEO title, not the best paid, in a network"
    else if( lead == "designated" )                      why <- "several CEOs"
    else if( lead == "no_paid" )                         { band <- "medium"; why <- "no paid people" }
    else if( lead == "parent" )                          { band <- "medium"; why <- "no local head: the parent's head, by related pay" }
    else if( lead == "imputed" && ! netw && top && ft && ( is.na(sec) | sec <= 0.8 ) )
                                                         { band <- "medium"; why <- "CEO inferred from pay" }
    else if( lead == "imputed" && netw )                 why <- "CEO inferred from pay, in a network"
    else if( lead == "imputed" )                         why <- "CEO inferred from pay: not clearly the top full-time person"
    else if( lead == "board_governed" )                  why <- "paid people but no CEO found"
    else                                                 why <- paste0( "CEO from the ", lead, " path" )
    # a CEO-level title marked as changing during the year, held by the
    # named CEO or a paid person: one band lower (F-053). Unpaid board titles
    # (PAST PRESIDENT, CHAIR ELECT) mark the chair's term, not the executive's
    trans <- any( .p_tmark & ( role.final == "CEO" | .p_paid ) )
    if( trans && band != "low" ) {
      band <- if( band == "high" ) "medium" else "low"
      why  <- if( is.na( why ) ) "transition year" else paste0( why, "; transition year" )
    } else if( trans ) why <- paste0( why, "; transition year" )
    .( org.ceo.confidence = band, org.ceo.review = why )
  }, by = object.id ]

  # ---- map back onto every row ---------------------------------------------------
  out <- merge( d[ , .( .row, object.id, person.id, role.position, role.source = .src,
                        role.primary = .primary ) ],
                p[ , .( object.id, person.id, role.final, role.board, role.ceo, role.method, org.leadership ) ],
                by = c( "object.id", "person.id" ), all.x = TRUE )
  data.table::setorder( out, .row )
  out[ ot, on = "object.id", `:=`( org.type = i.org.type, org.type.source = i.org.type.source ) ]
  out[ pt, on = "object.id", `:=`( org.ceo.parttime = i.org.ceo.parttime, org.volunteer = i.org.volunteer,
                                   org.leader.parttime = i.org.leader.parttime,
                                   org.board.parttime = i.org.board.parttime ) ]
  out[ nr, on = "object.id", org.network.review := i.org.network.review ]
  out[ cf, on = "object.id", `:=`( org.ceo.confidence = i.org.ceo.confidence, org.ceo.review = i.org.ceo.review ) ]

  res <- as.data.frame( comp.data )
  for( v in c( "role.position", "role.final", "role.board", "role.ceo",
               "role.source", "role.method", "role.primary", "org.leadership",
               "org.type", "org.type.source", "org.ceo.parttime", "org.volunteer",
               "org.leader.parttime", "org.board.parttime", "org.network.review",
               "org.ceo.confidence", "org.ceo.review" ) )
  { res[[v]] <- out[[v]] }

  if( diagnostics )
  {
    dg <- p[ , .( object.id, person.id, diag.desig = .desig, diag.chair_pattern = .chair_pattern,
                  diag.elig = .elig, diag.rule7 = .rule7 & .k7 %in% TRUE,
                  diag.th_ceo = .p_th_ceo, diag.th_not = .p_th_not, diag.th_out = .p_th_out,
                  diag.th_pick = .th_pick, diag.th_apply = .th_apply, diag.rules_role = .diag_rules ) ]
    dg <- merge( d[ , .( .row, object.id, person.id ) ], dg, by = c( "object.id", "person.id" ), all.x = TRUE )
    data.table::setorder( dg, .row )
    for( v in setdiff( names(dg), c( ".row", "object.id", "person.id" ) ) ) res[[v]] <- dg[[v]]
    for( k in c( "BOARD", "CEO", "OFFICER", "MANAGER", "PROFESSIONAL", "STAFF" ) )
      res[[ paste0( "diag.p_", k ) ]] <- if( is.null( probs ) || ! k %in% colnames( probs ) ) NA_real_ else probs[ , k ]
  }
  res
}




#' @title
#' clean up ceos function
#'
#' @description
#' Removes duplicate CEO rows within a filing. Not used by the pipeline:
#' `resolve_roles()` marks one row per person (`role.primary`) instead of
#' dropping rows.
#'
#' @export
#' @param comp.data A Part VII compensation data frame.
clean_up_ceos <- function(comp.data){
  df <- comp.data

  df = df[!duplicated(df[, c("ein", "dtk.name", "dtk.title", "title.standard")]) |
            df$title.standard != "CEO", ] #remove duplicates of ceos
  #but potential issues with multiple titles


  return(df)
}


#' @title
#' director correction function
#'
#' @description
#' Restores DIRECTOR for directors with no trustee box. Not used by the
#' pipeline: `resolve_roles()` settles board versus staff directors from the
#' checkboxes and pay.
#'
#' @export
#' @param df A Part VII compensation data frame.
director_correction <- function(df)
{

  df$title.standard <- ifelse(df$title.v7 == "DIRECTOR" &
                           df$dtk.indiv.trustee.x == 0 & df$dtk.inst.trustee.x == 0,
                           df$title.v7, df$title.standard)

  return(df)
}

# Title families never imputed CEO from pay (F-048): clinical, legal, academic,
# IT, HR / marketing and development jobs. On the round-0 and round-1 labels,
# none of the 1,326 paid people with such a title (and no chief-executive word)
# is the chief executive, though 137 of them are their filing's best paid.
never_ceo_pattern <- function()
  paste( "PHYSICIAN|\\bMD\\b|DOCTOR|SURGEON|HOSPITALIST|RADIOLOG|ANESTHESI|PATHOLOG|ONCOLOG|CARDIOLOG|PSYCHIATR|PEDIATRIC|NEUROLOG",
         "MEDICAL DIRECTOR|CHIEF MEDICAL|\\bCMO\\b|MEDICAL AFFAIRS|CHIEF OF (STAFF|MEDICINE|SURGERY)|DIVISION CHIEF",
         "NURS|\\bRN\\b|\\bCNO\\b|\\bCRNA\\b|PHARMAC|DENTIST|DENTAL|THERAPIST|PSYCHOLOGIST|OPTOMETR|VETERINAR|PODIATR",
         "COUNSEL|ATTORNEY|LAWYER|LEGAL|PROFESSOR|FACULTY|\\bDEAN\\b|PROVOST|LECTURER|RESEARCH|SCIENTIST",
         "INFORMATION OFFICER|TECHNOLOGY|\\bCTO\\b|SOFTWARE|ENGINEER|INFORMATICS|HUMAN RESOURCES|\\bHR\\b|MARKETING|COMMUNICATIONS|SALES",
         "DEVELOPMENT|ADVANCEMENT|FUNDRAIS|PHILANTHROP", sep = "|" )
