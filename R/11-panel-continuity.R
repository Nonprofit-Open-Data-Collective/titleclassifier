#' Check CEO picks against neighboring years of the same organization
#'
#' A panel step that runs after [resolve_roles()] on several years of an
#' organization's filings. It needs a person key that follows a person across
#' years (synthid's `EMP_ID`, for example); titleclassifier does not match
#' people across filings itself.
#'
#' A person is an *anchor* for a year when step 09 names them CEO with high or
#' medium confidence that year. For each filing, the anchors of the other
#' years within `window` years of the same organization who are listed in the
#' filing are compared with the filing's CEO pick:
#'
#' - **Confirmed.** The filing names one CEO and that person is a neighboring
#'   year's anchor. A low-confidence pick moves to medium. On the refinement
#'   lab's labels (rounds 0 and 1, 2010-2024; FINDINGS F-055) these low picks
#'   were right 91.8% of the time (122 filings), against 67% for the rest of
#'   the low band.
#' - **Contradicted.** A neighboring year's anchor is listed in the filing but
#'   not named CEO. The pick moves to low, so [ceo_review_queue()] sends it
#'   for review, and `org.ceo.neighbor` names the anchor for the reviewer.
#'   These picks were right 38-41% of the time (79 filings).
#'
#' Continuity changes confidence only, never the pick. Used to pick, it
#' breaks more filings than it fixes: in a changeover or co-CEO year the
#' neighboring year's CEO is often one of two real CEOs (F-055).
#'
#' @param x the output of [resolve_roles()] for several tax years, with the
#'   columns named by `person`, `org` and `year`.
#' @param person name of the cross-year person key column.
#' @param org name of the organization key column (an EIN).
#' @param year name of the tax-year column.
#' @param window how many years before and after count as neighbors.
#'
#' @return `x` with `org.ceo.confidence` and `org.ceo.review` updated and
#'   one column added: `org.ceo.neighbor`, per filing, the person keys of the
#'   neighboring years' anchors listed in the filing ("; "-separated), NA
#'   when there are none.
#' @export
ceo_panel_continuity <- function( x, person = "EMP_ID", org = "ein", year = "taxyr", window = 2 )
{
  need <- c( person, org, year, "object.id", "person.id", "role.final", "org.ceo.confidence", "org.ceo.review" )
  miss <- setdiff( need, names( x ) )
  if( length( miss ) ) stop( "ceo_panel_continuity(): missing columns: ", paste( miss, collapse = ", " ) )
  d <- data.table::data.table( .i = seq_len( nrow( x ) ), object.id = x$object.id, person.id = x$person.id,
                               pkey = as.character( x[[ person ]] ), org = as.character( x[[ org ]] ),
                               yr = suppressWarnings( as.integer( x[[ year ]] ) ),
                               ceo = x$role.final %in% "CEO", band = as.character( x$org.ceo.confidence ), why = as.character( x$org.ceo.review ) )
  # one row per person per filing
  pp <- unique( d[ ! is.na( pkey ) & nzchar( pkey ) & ! is.na( yr ), .( ceo = any( ceo ) ), by = .( object.id, org, yr, pkey, band ) ] )
  anc <- unique( pp[ ceo == TRUE & band %in% c( "high", "medium" ), .( org, yr, pkey ) ] )
  offs <- setdiff( -window:window, 0L )
  nb <- unique( data.table::rbindlist( lapply( offs, function( k ) anc[ , .( org, yr = yr - k, pkey ) ] ) ) )
  hit <- pp[ nb, on = c( "org", "yr", "pkey" ), nomatch = 0 ]
  f <- pp[ , .( n_ceo = sum( ceo ), ceo_key = pkey[ ceo ][ 1 ] ), by = object.id ]
  h <- hit[ , .( anchors = paste( sort( unique( pkey ) ), collapse = "; " ),
                 contra = any( ! ceo ), confirm_keys = list( pkey[ ceo ] ) ), by = object.id ]
  f <- merge( f, h, by = "object.id", all.x = TRUE )
  f[ , confirm := ! is.na( anchors ) & n_ceo == 1 &
       vapply( seq_len( .N ), function( i ) ceo_key[ i ] %in% unlist( confirm_keys[ i ] ), logical( 1 ) ) ]
  f[ is.na( contra ), contra := FALSE ]
  # apply per filing: contradiction wins over confirmation
  fb <- unique( d[ , .( object.id, band, why ) ] )
  fb <- fb[ ! duplicated( object.id ) ]
  fb[ f, on = "object.id", `:=`( contra = i.contra, confirm = i.confirm, anchors = i.anchors ) ]
  fb[ , `:=`( band1 = band, why1 = why ) ]
  fb[ contra %in% TRUE, `:=`( band1 = "low",
       why1 = ifelse( is.na( why ), "a neighboring year's CEO is listed but not named CEO",
                      paste0( why, "; a neighboring year's CEO is listed but not named CEO" ) ) ) ]
  fb[ ! contra %in% TRUE & confirm %in% TRUE & band == "low", `:=`( band1 = "medium",
       why1 = paste0( why, "; confirmed by a neighboring year's CEO" ) ) ]
  m <- match( x$object.id, fb$object.id )
  x$org.ceo.confidence <- fb$band1[ m ]
  x$org.ceo.review     <- fb$why1[ m ]
  x$org.ceo.neighbor   <- fb$anchors[ m ]
  x
}
