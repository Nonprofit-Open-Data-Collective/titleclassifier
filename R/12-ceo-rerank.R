# 12-ceo-rerank.R
# A second pass over the CEO picks that step 09 rates low (FINDINGS.md F-059,
# F-060). The model ships in inst/extdata/ceo-ranker/ and is trained by
# data-raw/partvii-validation/56-ceo-ranker-ship.R, which uses
# ceo_rank_features() below so training and prediction share one definition.

utils::globalVariables( c( ".own", ".rel", ".hrs", ".hrel", ".tru", ".off", ".key", ".hic", ".fmr", ".s9",
  ".t", ".t0", ".pkey", ".org", ".yr", ".band", ".why", ".lead", ".path", ".role", ".prim", ".pc",
  "own_max", "rel_max", "hrs_max", "t_head", "t_ceo", "own", "rel", "hrs", "s9", "pkey", "org", "yr", "band",
  "first_yr", "n_ceo09", ".i", ".pick", ".chg", "ceo.rank.score", "role.primary", "role.ceo", "org.leadership", "org.ceo.review", "role.final", "org.ceo.confidence", "object.id", "person.id", "title.raw", "formtype", "p_BOARD", "p_CEO", "p_OFFICER", "p_MANAGER", "p_PROFESSIONAL", "p_STAFF", "p_CEO_max", "p_CEO_rank", "own_rank", "rel_rank", "tot_rank", "hrs_rank", "n_people", "n_paid", "n_ft", "n_head", "n_ceo_t", "n_s9", "own_pct", "rel_pct", "hrs_pct", "own_gap", "head_own_rank", "ceo09_prev", "ceo09_next", "listed_prev", "listed_next", "tenure", "n_ceo09_hm", ".ez", "t_pres", "t_ed", "t_admin", "t_gm", "t_chair", "t_vice", "t_cfo", "t_coo", "t_sec", "t_dir", "t_former", "t_interim", "t_date", "t_qual", "t_founder", "t_n", "i.s9", "dtk.comp", "dtk.hours", "tot.comp", "tot.hours", "i.band", "i.first_yr", "i.n_years", "i.n_ceo09", "n_years", "r", "b", "s", "n9",
  ".score", "pick", "i.pick", "i.s", "changed", "i.changed", "rk", ".fb" ) )

.ceo_rank_reasons <- c(
  no_paid = "no paid people", net_pay = "CEO inferred from pay, in a network",
  paid_none = "paid people but no CEO found", transition = "transition year",
  pay = "CEO inferred from pay", title_not_paid = "CEO title, not the best paid",
  several = "several CEOs", net_member = "network member", model_path = "CEO from the model path",
  not_top_ft = "not clearly the top full-time person", parent = "no local head",
  contra = "a neighboring year's CEO is listed but not named CEO",
  confirm = "confirmed by a neighboring year's CEO" )


#' @title
#' features for the CEO ranker
#'
#' @description
#' Builds the person-level features the CEO ranker uses, from the output of
#' [resolve_roles()] (after [ceo_panel_continuity()] when a person key is
#' available). One row per person per filing. The features are:
#' - the person's pay, related pay, hours and Part VII boxes;
#' - title families (head, CEO, vice, finance, former, interim, dated, ...);
#' - the role model's class probabilities ([predict_roles()]);
#' - the person against the roster: pay, hours and head-title ranks and shares;
#' - step 09's own call: whether it named the person CEO, by which path, the
#'   filing's leadership type, confidence band and review reasons;
#' - with a person key, the same person in other years of the organization:
#'   listed and named CEO (at high or medium confidence) the year before and
#'   after, tenure, and how many years step 09 named them CEO.
#'
#' @return A list: `keys`, a data.table with `object.id`, `person.id`,
#'   `s9` (step 09 named them CEO) and `band`; and `X`, a numeric matrix with
#'   one row per row of `keys`.
#'
#' @export
#' @param x The output of [resolve_roles()], one or more filings.
#' @param person name of the cross-year person key column, or `NULL`.
#' @param org name of the organization key column.
#' @param year name of the tax-year column.
ceo_rank_features <- function( x, person = "EMP_ID", org = "ein", year = "taxyr" )
{
  d <- data.table::as.data.table( x )
  need <- c( "object.id", "person.id", "role.final", "org.ceo.confidence" )
  miss <- setdiff( need, names( d ) )
  if( length( miss ) ) stop( "ceo_rank_features(): missing columns: ", paste( miss, collapse = ", " ) )
  # without the Part VII columns, the totals stand in (pay and hours)
  if( ! "dtk.comp" %in% names( d ) && "tot.comp" %in% names( d ) ) d[ , dtk.comp := tot.comp ]
  if( ! "dtk.hours" %in% names( d ) && "tot.hours" %in% names( d ) ) d[ , dtk.hours := tot.hours ]
  for( v in c( "dtk.comp", "dtk.comp.rltd", "dtk.hours", "dtk.hours.rltd", "dtk.indiv.trustee.x", "dtk.inst.trustee.x",
               "dtk.officer.x", "dtk.key.empl.x", "dtk.high.comp.x", "dtk.former.x", "title.raw", "org.ceo.review",
               "org.leadership", "role.ceo", "role.primary", "formtype" ) )
  { if( ! v %in% names( d ) ) data.table::set( d, j = v, value = rep( NA, nrow( d ) ) ) }
  num <- function( v ) { v <- suppressWarnings( as.numeric( v ) ); v[ is.na( v ) ] <- 0; v }
  chr <- function( v ) { v <- as.character( v ); v[ is.na( v ) ] <- ""; v }
  pr <- predict_roles( x, prob = TRUE )
  if( is.null( pr ) ) pr <- matrix( 0, nrow( d ), length( .role_classes ), dimnames = list( NULL, .role_classes ) )
  colnames( pr ) <- paste0( "p_", colnames( pr ) )
  d <- cbind( d, pr )
  d[ , `:=`( .pkey = if( ! is.null( person ) && person %in% names( d ) ) chr( d[[ person ]] ) else "",
             .org = if( org %in% names( d ) ) chr( d[[ org ]] ) else "",
             .yr = if( year %in% names( d ) ) suppressWarnings( as.integer( d[[ year ]] ) ) else NA_integer_ ) ]
  d[ , .prim := if( all( is.na( role.primary ) ) ) seq_len( .N ) == 1 else role.primary %in% TRUE, by = .( object.id, person.id ) ]
  p <- d[ , .( .own = max( num( dtk.comp ) ), .rel = max( num( dtk.comp.rltd ) ),
               .hrs = max( num( dtk.hours ) ), .hrel = max( num( dtk.hours.rltd ) ),
               .tru = max( pmax( num( dtk.indiv.trustee.x ), num( dtk.inst.trustee.x ) ) ),
               .off = max( num( dtk.officer.x ) ), .key = max( num( dtk.key.empl.x ) ),
               .hic = max( num( dtk.high.comp.x ) ), .fmr = max( num( dtk.former.x ) ),
               .s9 = any( role.final %in% "CEO" ), .t = paste( unique( chr( title.raw ) ), collapse = " | " ),
               .role = chr( role.final[ .prim ][1] ), .path = chr( role.ceo[ ! is.na( role.ceo ) ][1] ),
               .band = chr( org.ceo.confidence[1] ), .why = chr( org.ceo.review[1] ), .lead = chr( org.leadership[1] ),
               .ez = any( grepl( "EZ", chr( formtype ) ) ),
               p_BOARD = max( p_BOARD ), p_CEO = max( p_CEO ), p_OFFICER = max( p_OFFICER ), p_MANAGER = max( p_MANAGER ),
               p_PROFESSIONAL = max( p_PROFESSIONAL ), p_STAFF = max( p_STAFF ),
               pkey = .pkey[1], org = .org[1], yr = .yr[1] ), by = .( object.id, person.id ) ]
  t  <- toupper( p$.t )
  t0 <- gsub( "VICE[- ]?PRESIDENT|\\bVP\\b|\\bSVP\\b|\\bEVP\\b|VICE[- ]?CHAIR", " ", t )
  g  <- function( pat, s = t ) as.numeric( grepl( pat, s ) )
  p[ , `:=`(
    t_ceo = g( "\\bCEO\\b|CHIEF EXECUTIVE", t0 ), t_pres = g( "\\bPRES(IDENT)?\\b", t0 ),
    t_ed = g( "EXECUTIVE DIRECTOR|\\bEXEC(\\.)? DIR", t0 ), t_admin = g( "ADMINISTRATOR|SUPERINTENDENT|HEAD OF SCHOOL|PRINCIPAL", t0 ),
    t_gm = g( "GENERAL MANAGER|MANAGING DIRECTOR", t0 ), t_chair = g( "CHAIR" ), t_vice = g( "VICE|\\bVP\\b|\\bSVP\\b|\\bEVP\\b" ),
    t_cfo = g( "\\bCFO\\b|FINANC|TREASURER|CONTROLLER" ), t_coo = g( "\\bCOO\\b|OPERATING|OPERATIONS" ),
    t_sec = g( "SECRETARY" ), t_dir = g( "\\bDIRECTOR\\b|TRUSTEE|BOARD MEMBER" ),
    t_former = g( "FORMER|PAST|RETIRED|EMERIT" ), t_interim = g( "INTERIM|ACTING" ),
    t_date = g( "\\d{1,2}/\\d{2,4}|THRU|THROUGH|UNTIL|BEGAN|EFFECTIVE|START|\\bAS OF\\b|SINCE" ),
    t_qual = as.numeric( grepl( "(PRESIDENT|CEO|DIRECTOR)[ ,-]+(OF|FOR|-|,)\\s*[A-Z]", t0 ) | grepl( "MARKET|REGION|DIVISION|CAMPUS|HOSPITAL", t ) ),
    t_founder = g( "FOUNDER" ), t_n = lengths( strsplit( p$.t, " | ", fixed = TRUE ) ) ) ]
  p[ , t_head := pmax( t_ceo, t_pres, t_ed, t_admin, t_gm ) ]
  # the person against the roster
  p[ , `:=`( own = log1p( .own ), rel = log1p( .rel ), hrs = .hrs ) ]
  p[ , `:=`( own_rank = data.table::frank( -.own, ties.method = "min" ), rel_rank = data.table::frank( -.rel, ties.method = "min" ),
             tot_rank = data.table::frank( -( .own + .rel ), ties.method = "min" ), hrs_rank = data.table::frank( -.hrs, ties.method = "min" ),
             n_people = .N, n_paid = sum( .own + .rel > 0 ), n_ft = sum( .hrs >= 35 ), n_head = sum( t_head ), n_ceo_t = sum( t_ceo ),
             n_s9 = sum( .s9 ), own_max = max( .own ), rel_max = max( .rel ), hrs_max = max( .hrs ),
             p_CEO_max = max( p_CEO ), p_CEO_rank = data.table::frank( -p_CEO, ties.method = "min" ) ), by = object.id ]
  p[ , `:=`( own_pct = ifelse( own_max > 0, .own / own_max, 0 ), rel_pct = ifelse( rel_max > 0, .rel / rel_max, 0 ),
             hrs_pct = ifelse( hrs_max > 0, .hrs / hrs_max, 0 ) ) ]
  p[ , `:=`( own_gap = log1p( .own ) - log1p( max( c( 0, .own[ -which.max( .own ) ] ) ) ),
             head_own_rank = data.table::frank( -ifelse( t_head > 0, .own, -1 ), ties.method = "min" ) ), by = object.id ]
  # the same person in other years of the organization
  p[ , s9 := .s9 ][ , band := .band ]
  pan <- p[ nzchar( pkey ) & ! is.na( yr ), .( s9 = any( s9 ), band = band[1] ), by = .( org, pkey, yr ) ]
  for( k in c( -1L, 1L ) )
  {
    nb <- data.table::copy( pan )[ , yr := yr - k ]
    nm <- if( k > 0 ) "next" else "prev"
    p[ nb, on = c( "org", "pkey", "yr" ), ( paste0( "ceo09_", nm ) ) := as.numeric( i.s9 & i.band %in% c( "high", "medium" ) ) ]
    p[ nb, on = c( "org", "pkey", "yr" ), ( paste0( "listed_", nm ) ) := 1 ]
  }
  for( v in c( "ceo09_prev", "ceo09_next", "listed_prev", "listed_next" ) )
  { if( ! v %in% names( p ) ) p[ , ( v ) := 0 ]; data.table::set( p, which( is.na( p[[ v ]] ) ), v, 0 ) }
  ten <- pan[ , .( first_yr = min( yr ), n_years = data.table::uniqueN( yr ), n_ceo09 = sum( s9 & band %in% c( "high", "medium" ) ) ), by = .( org, pkey ) ]
  p[ ten, on = c( "org", "pkey" ), `:=`( tenure = yr - i.first_yr, n_years = i.n_years,
                                         n_ceo09_hm = i.n_ceo09 - as.numeric( s9 & band %in% c( "high", "medium" ) ) ) ]
  p[ ! nzchar( pkey ) | is.na( yr ), `:=`( tenure = 0, n_years = 1, n_ceo09_hm = 0 ) ]
  # step 09's call
  why <- vapply( .ceo_rank_reasons, function( r ) as.numeric( grepl( r, p$.why, fixed = TRUE ) ), numeric( nrow( p ) ) )
  if( is.null( dim( why ) ) ) why <- matrix( why, nrow = nrow( p ) )
  colnames( why ) <- paste0( "why_", names( .ceo_rank_reasons ) )
  oh <- function( v, levels, pre ) { m <- vapply( levels, function( l ) as.numeric( v == l ), numeric( length( v ) ) )
    if( is.null( dim( m ) ) ) m <- matrix( m, nrow = length( v ) ); colnames( m ) <- paste0( pre, gsub( "[^a-z_]", "_", tolower( levels ) ) ); m }
  X <- cbind(
    as.matrix( p[ , .( own, rel, hrs, hrel = .hrel, tru = .tru, off = .off, key = .key, hic = .hic, former = .fmr, s9 = as.numeric( s9 ),
                       t_ceo, t_pres, t_ed, t_admin, t_gm, t_chair, t_vice, t_cfo, t_coo, t_sec, t_dir, t_former, t_interim,
                       t_date, t_qual, t_founder, t_n, t_head,
                       p_BOARD, p_CEO, p_OFFICER, p_MANAGER, p_PROFESSIONAL, p_STAFF, p_CEO_max, p_CEO_rank,
                       own_rank, rel_rank, tot_rank, hrs_rank, n_people, n_paid, n_ft, n_head, n_ceo_t, n_s9,
                       own_pct, rel_pct, hrs_pct, own_gap, head_own_rank, form_ez = as.numeric( .ez ),
                       ceo09_prev, ceo09_next, listed_prev, listed_next, tenure, n_years, n_ceo09_hm ) ] ),
    why,
    oh( p$.band, c( "high", "medium", "low" ), "band_" ),
    oh( p$.lead, c( "designated", "imputed", "model", "parent", "thesaurus", "board_governed", "no_paid" ), "lead_" ),
    oh( p$.path, c( "designated", "imputed", "model", "parent", "co-ceo", "interim", "thesaurus" ), "path_" ),
    oh( p$.role, c( .role_classes, "DUAL" ), "role_" ) )
  list( keys = p[ , .( object.id, person.id, s9, band ) ], X = X )
}


# load the shipped ranker once per session; NULL when xgboost or the model is missing
# board office from a title, by step 09's fallback rules (R/09-conditional-logic.R)
.board_office <- function( std, raw )
{
  s <- toupper( as.character( std ) ); r <- toupper( as.character( raw ) )
  s[ is.na( s ) ] <- ""; r[ is.na( r ) ] <- ""
  t <- ifelse( nzchar( s ), s, r )
  data.table::fcase(
    grepl( "\\b(PAST|FORMER|EX|EMERITUS|DESIGNEE|ALUMNI)\\b", t ),   "MEMBER",
    grepl( "ASS(T|ISTANT)|DEPUTY", t ),                             "MEMBER",
    grepl( "VICE (PRESIDENT|CHAIR)|\\bVP\\b", t ),                  "VICE CHAIR",
    grepl( "PRESIDENT|CHAIR", t ),                                  "CHAIR",
    grepl( "SEC.*TREAS|TREAS.*SEC|SERETARY.*TREAS", t ),            "SECRETARY TREASURER",
    grepl( "SECRETARY", t ),                                        "SECRETARY",
    grepl( "TREASURER", t ),                                        "TREASURER",
    default = "MEMBER" )
}

.ceo_ranker_cache <- new.env( parent = emptyenv() )
.ceo_ranker <- function()
{
  if( ! requireNamespace( "xgboost", quietly = TRUE ) ) return( NULL )
  if( is.null( .ceo_ranker_cache$rank ) )
  {
    dir <- system.file( "extdata", "ceo-ranker", package = "titleclassifier" )
    if( ! nzchar( dir ) ) dir <- file.path( "inst", "extdata", "ceo-ranker" )   # source tree
    if( ! file.exists( file.path( dir, "ranker.ubj" ) ) ) return( NULL )
    .ceo_ranker_cache$rank <- xgboost::xgb.load( file.path( dir, "ranker.ubj" ) )
    .ceo_ranker_cache$has  <- xgboost::xgb.load( file.path( dir, "has-ceo.ubj" ) )
    .ceo_ranker_cache$features <- readLines( file.path( dir, "feature-names.txt" ) )
    th <- utils::read.csv( file.path( dir, "thresholds.csv" ) )
    .ceo_ranker_cache$t1 <- th$t1[1]; .ceo_ranker_cache$t2 <- th$t2[1]
  }
  .ceo_ranker_cache
}

# the ranker's score: the filing's has-CEO probability (the highest
# per-person probability) times each person's ranker share relative to the
# top person, so the top person scores the has-CEO probability
.ceo_rank_score <- function( keys, r, b )
{
  k <- data.table::copy( keys )[ , `:=`( r = r, b = b ) ]
  k[ , s := { e <- exp( r - max( r ) ); max( b ) * e / max( e ) }, by = object.id ]
  k$s
}


#' @title
#' re-rank low-confidence CEO picks with the CEO ranker
#'
#' @description
#' A second pass after [resolve_roles()] and [ceo_panel_continuity()]. For
#' each filing whose `org.ceo.confidence` is in `bands` (by default only
#' "low"), the shipped CEO ranker scores every person. It is a pairwise
#' xgboost ranker together with a has-CEO model, using [ceo_rank_features()].
#' What the filing then names depends on `mode`:
#' - "swap" (the default): the ranker may change who the CEO is but not
#'   how many there are. Where step 09 named n people CEO, the ranker's top
#'   n are named. Where step 09 named no one, the top person is named only
#'   when the score clears `t_add`.
#' - "replace": the top person when the score clears the shipped threshold
#'   `t1`, and a second person when theirs clears `t2`; otherwise no CEO.
#'
#' The two modes win on different labels (FINDINGS F-062):
#' - On the earlier hand-labeled sets (`ceo-sample` and `ceo-holdout`, 876
#'   filings), replace mode names CEOs in filings labeled as having none
#'   (often a part-time treasurer or secretary). It is 5.7 points below the
#'   October 2026 panel's labels, a significant loss. Swap mode is 1.4 points
#'   above them (95% interval -0.8 to 3.6).
#' - On the refinement lab's development filings (out of fold, F-060),
#'   replace mode lifts the low band from 68% to 83% right; swap mode reaches
#'   74.5%. These shares count a filing right when one of two labeled CEOs
#'   is named. Scored on the exact set of CEOs, as on the earlier sets, the
#'   low band is 63.1% (step 09), 69.3% (swap) and 70.3% (replace) (F-063).
#'   Dropping step 09's second CEO (`t_keep`) loses on both label sets: most
#'   such filings are changeover years with two real CEOs.
#'
#' Swap is the default because its errors are bounded: it never names a CEO
#' in a filing step 09 left without one unless the score is high. In either
#' mode the confidence stays "low": no part of the low band reached the 96%
#' bar for acceptance without review (F-059).
#'
#' Changes, per re-ranked filing:
#' - a newly named person's primary row becomes CEO, with `role.ceo`
#'   "ranker";
#' - a person step 09 named CEO and the ranker does not loses the CEO role,
#'   which becomes the role model's best non-CEO role; when that role is
#'   BOARD, `role.board` is read from the title as in step 09 (a newly named
#'   CEO holds no board office);
#' - `org.leadership` becomes "ranker" when the ranker names someone, and
#'   "board_governed" when it names no one;
#' - `org.ceo.review` adds "re-ranked by the CEO model" when the picks
#'   changed.
#'
#' Returns `x` unchanged, with a warning, when xgboost is not installed.
#'
#' @return `x` with the changes above and one column added: `ceo.rank.score`,
#'   the ranker's score for every person in a re-ranked filing (NA
#'   elsewhere).
#'
#' @export
#' @inheritParams ceo_rank_features
#' @param bands the confidence bands to re-rank.
#' @param mode "swap" (the default) or "replace"; see the description.
#' @param t_add in swap mode, the score the top person needs to be named CEO
#'   in a filing where step 09 named no one. Use a value above 1 to never
#'   add a CEO.
#' @param t_keep in swap mode, where step 09 named two or more CEOs, the
#'   score the ranker's second and later picks need to stay CEO; the top
#'   pick always stays. The default 0 keeps them all (no CEO is dropped);
#'   dropping lost on both label sets (F-063).
ceo_rerank <- function( x, person = "EMP_ID", org = "ein", year = "taxyr", bands = "low",
                        mode = c( "swap", "replace" ), t_add = 0.8, t_keep = 0 )
{
  mode <- match.arg( mode )
  m <- .ceo_ranker()
  if( is.null( m ) ) { warning( "ceo_rerank(): xgboost or the shipped ranker is not available; x is returned unchanged" ); return( x ) }
  F <- ceo_rank_features( x, person = person, org = org, year = year )
  X <- F$X
  miss <- setdiff( m$features, colnames( X ) )
  if( length( miss ) ) X <- cbind( X, matrix( 0, nrow( X ), length( miss ), dimnames = list( NULL, miss ) ) )
  X <- X[ , m$features, drop = FALSE ]
  r <- stats::predict( m$rank, xgboost::xgb.DMatrix( X ) )
  b <- stats::predict( m$has, xgboost::xgb.DMatrix( X ) )
  k <- F$keys[ , s := .ceo_rank_score( F$keys, r, b ) ]
  k <- k[ band %in% bands ]
  k[ , rk := data.table::frank( -s, ties.method = "first" ), by = object.id ]
  if( mode == "replace" ) k[ , pick := ( rk == 1 & s >= m$t1 ) | ( rk == 2 & s >= m$t2 ) ] else
  {
    k[ , n9 := sum( s9 %in% TRUE ), by = object.id ]
    k[ , pick := ( n9 > 0 & ( rk == 1 | ( rk <= n9 & s >= t_keep ) ) ) | ( n9 == 0 & rk == 1 & s >= t_add ) ]
    k[ , n9 := NULL ]
  }
  k[ , changed := any( pick != s9 ), by = object.id ]

  d <- data.table::as.data.table( x )
  d[ , .i := seq_len( .N ) ]
  d[ , ceo.rank.score := NA_real_ ]
  d[ k, on = c( "object.id", "person.id" ), `:=`( ceo.rank.score = i.s, .pick = i.pick, .chg = i.changed ) ]
  ch <- d$.chg %in% TRUE
  if( any( ch ) )
  {
    if( ! "role.primary" %in% names( d ) ) d[ , role.primary := ! duplicated( paste( object.id, person.id ) ) ]
    # the role model's best non-CEO role, for a dropped CEO
    pr <- predict_roles( x, prob = TRUE )
    fb <- if( is.null( pr ) ) rep( "OFFICER", nrow( d ) ) else
      colnames( pr )[ -2 ][ max.col( pr[ , -2, drop = FALSE ], ties.method = "first" ) ]
    d[ , .fb := fb ]
    drop <- ch & d$role.final %in% "CEO" & ! d$.pick %in% TRUE
    d[ drop, `:=`( role.final = .fb, role.ceo = NA_character_ ) ]
    add <- ch & d$.pick %in% TRUE & d$role.primary %in% TRUE & ! d$role.final %in% "CEO"
    d[ add, `:=`( role.final = "CEO", role.ceo = "ranker" ) ]
    # board office: a dropped CEO who becomes BOARD gets one, read from the
    # title as in step 09; a new CEO holds none
    if( ! "role.board" %in% names( d ) ) d[ , role.board := NA_character_ ] else
      if( ! is.character( d$role.board ) ) d[ , role.board := as.character( role.board ) ]
    d[ drop | add, role.board := NA_character_ ]
    tb <- drop & d$role.final %in% "BOARD"
    if( any( tb ) )
      d[ tb, role.board := .board_office( if( "title.standard" %in% names( d ) ) title.standard else NA, title.raw ) ]
    d[ ch, org.leadership := if( any( .pick %in% TRUE ) ) "ranker" else "board_governed", by = object.id ]
    d[ ch, org.ceo.review := ifelse( is.na( org.ceo.review ), "re-ranked by the CEO model",
                                     paste0( org.ceo.review, "; re-ranked by the CEO model" ) ) ]
    d[ , .fb := NULL ]
  }
  d[ , c( ".pick", ".chg" ) := NULL ]
  data.table::setorder( d, .i ); d[ , .i := NULL ]
  if( data.table::is.data.table( x ) ) d else as.data.frame( d )
}
