#' Send low-confidence CEO picks for review, and apply the decisions
#'
#' Step 09 ([resolve_roles()]) rates each filing's CEO pick in
#' `org.ceo.confidence`. The low band (about 4 in 10 filings, but more than
#' 9 in 10 of the errors on the round-1 labels; F-051) is worth a second look
#' by a person or a language model. These three functions make that a
#' round trip:
#'
#' 1. `ceo_review_queue()` writes one case per filing: the roster, with each
#'    person's title, hours, pay, position boxes and current role.
#' 2. `ceo_review_prompt()` gives the instructions for a reviewer, condensed
#'    from the refinement lab's labeling guide. Give the reviewer the prompt
#'    and a batch of cases. It answers with one CSV line per filing.
#' 3. `apply_ceo_review()` reads those answers back into the step 09 output.
#'
#' The package calls no model itself: send the cases with any client.
#'
#' @param x The output of [resolve_roles()].
#' @param bands The confidence bands to queue (default `"low"`).
#' @param file Optional path: also write the queue there as a CSV.
#' @return `ceo_review_queue()`: a data frame, one row per filing, with
#'   `object.id`, `ein`, `org.name`, `taxyr`, `formtype`,
#'   `org.ceo.confidence`, `org.ceo.review`, `current_ceo` (person ids,
#'   `;`-separated) and `case` (the text to review).
#' @export
ceo_review_queue <- function( x, bands = "low", file = NULL )
{
  d <- data.table::as.data.table( x )
  need <- c( "object.id", "person.id", "role.final", "org.ceo.confidence", "org.ceo.review" )
  if( ! all( need %in% names(d) ) )
    stop( "x must be the output of resolve_roles(): missing ", paste( setdiff( need, names(d) ), collapse = ", " ) )
  d <- d[ org.ceo.confidence %in% bands ]
  if( ! nrow(d) ) return( data.frame() )
  if( "role.primary" %in% names(d) ) d <- d[ role.primary %in% TRUE ]
  for( v in setdiff( c( "ein", "org.name", "taxyr", "formtype" ), names(d) ) ) d[ , (v) := NA_character_ ]
  col <- function( v, alt = NULL ) {
    for( k in c( v, alt ) ) if( k %in% names(d) ) return( as.character( d[[k]] ) )
    rep( NA_character_, nrow(d) )
  }
  num <- function(v) { z <- suppressWarnings( as.numeric( col(v) ) ); z[ is.na(z) ] <- 0; z }
  box <- function(v) suppressWarnings( as.numeric( col(v) ) ) %in% 1
  d[ , `:=`( .name  = col( "dtk.name", "F9_07_COMP_DTK_NAME_PERS" ),
             .title = col( "title.raw" ),
             .hrs   = num( "tot.hours" ),
             .pay   = num( "tot.comp" ),
             .rpay  = num( "dtk.comp.rltd" ),
             .boxes = paste0( ifelse( box( "dtk.indiv.trustee.x" ) | box( "dtk.inst.trustee.x" ), "T", "" ),
                              ifelse( box( "dtk.officer.x" ), "O", "" ),
                              ifelse( box( "dtk.key.empl.x" ), "K", "" ),
                              ifelse( box( "dtk.high.comp.x" ), "H", "" ),
                              ifelse( box( "former.x" ), " former", "" ) ) ) ]
  d[ , .line := sprintf( "%s | %s | %s | %g h | $%s | %s | %s%s",
                         person.id, .name, .title, .hrs, format( .pay, big.mark = ",", scientific = FALSE ),
                         ifelse( nzchar( .boxes ), .boxes, "-" ), role.final,
                         ifelse( .rpay > 0, sprintf( " (related orgs pay $%s)", format( .rpay, big.mark = ",", scientific = FALSE ) ), "" ) ) ]
  q <- d[ , .( ein = col1( ein ), org.name = col1( org.name ), taxyr = col1( taxyr ), formtype = col1( formtype ),
               org.ceo.confidence = org.ceo.confidence[1], org.ceo.review = col1( org.ceo.review ),
               current_ceo = paste( person.id[ role.final %in% "CEO" ], collapse = ";" ),
               case = paste0( "FILING ", object.id[1], " | ", col1( org.name ), " | EIN ", col1( ein ),
                              " | tax year ", col1( taxyr ), " | form ", col1( formtype ),
                              "\nflag: ", ifelse( is.na( col1( org.ceo.review ) ), "-", col1( org.ceo.review ) ),
                              "\nperson_id | name | title | hours/week | pay reported | boxes | current role\n",
                              paste( .line[ order( -.pay ) ], collapse = "\n" ) ) ),
          by = object.id ]
  q <- as.data.frame( q )
  if( ! is.null( file ) ) utils::write.csv( q, file, row.names = FALSE )
  q
}

col1 <- function(v) if( is.null(v) ) NA_character_ else as.character( v[1] )

#' @rdname ceo_review_queue
#' @return `ceo_review_prompt()`: the reviewer's instructions, one string.
#' @export
ceo_review_prompt <- function()
{
  paste(
"You review the chief executive of US nonprofits from Form 990 Part VII rosters.",
"Each case is one filing: the organization, then one line per person with their",
"title, weekly hours, pay from this organization, position boxes (T trustee,",
"O officer, K key employee, H highest compensated), and the role an automatic",
"classifier gave them. Decide who is the chief executive: the person who runs",
"the organization day to day in that year.",
"",
"Rules:",
"- At most one chief executive per filing, except co-chief executives and a",
"  year with an outgoing and an incoming one.",
"- None at all when no one runs the organization as its executive: a board-run",
"  organization whose paid people are part-time helpers, or an all-volunteer board.",
"- An executive title names the chief executive, whatever the hours or pay: CEO,",
"  President & CEO, chief executive, executive director. Not a branch or function",
"  head (\"Executive Director, Boston\", \"Executive Director of Finance\").",
"- A separately filing subsidiary's own head is its chief executive. When the",
"  filing lists both the subsidiary's full-time head and the parent system's CEO",
"  (a few hours here, often paid by related organizations), choose the local head.",
"  If the filing lists no head of its own, the parent system's CEO or president",
"  listed in the filing is the chief executive.",
"- A treasurer, secretary or vice president is never the chief executive because",
"  of hours or pay, except in membership organizations (union locals, veterans",
"  posts, lodges) where a paid secretary, treasurer or business manager runs the",
"  organization beside an unpaid president.",
"- Physicians, nurses, medical directors, counsel, professors, IT, HR, marketing",
"  and development staff are not the chief executive, however well paid.",
"- A trustee president working a few hours for little or no pay chairs the board;",
"  a well-paid president who is the best-paid person is the chief executive even",
"  when few hours are reported.",
"- Arts organizations: a full-time, top-paid artistic director beside a managing",
"  or executive director is a co-chief executive.",
"",
"Answer with CSV only, header first, one line per filing:",
"object.id,ceo_person_ids,confidence,note",
"ceo_person_ids: the person_id values of the chief executive(s), separated by ;",
"or NONE. confidence: high, medium or low. note: the decisive evidence, a short",
"phrase. Quote fields that contain commas.",
    sep = "\n" )
}

#' @rdname ceo_review_queue
#' @param decisions A data frame (or CSV path) of review answers, with
#'   columns `object.id` and `ceo_person_ids` (person ids separated by `;`, or
#'   `NONE`), and optionally `confidence` and `note`.
#' @return `apply_ceo_review()`: `x` with the reviewed filings' CEOs
#'   replaced. A new CEO gets `role.final` "CEO" and `role.ceo` "reviewed"; a
#'   CEO the review rejects becomes OFFICER if paid, else BOARD (MEMBER).
#'   `org.ceo.confidence` becomes "reviewed" and `org.ceo.review` holds the
#'   note. Person ids not in the filing are skipped with a warning.
#' @export
apply_ceo_review <- function( x, decisions )
{
  if( is.character( decisions ) ) decisions <- utils::read.csv( decisions, stringsAsFactors = FALSE )
  dec <- data.table::as.data.table( decisions )
  if( ! all( c( "object.id", "ceo_person_ids" ) %in% names(dec) ) )
    stop( "decisions need columns object.id and ceo_person_ids" )
  if( ! "note" %in% names(dec) ) dec[ , note := NA_character_ ]
  dec[ , `:=`( object.id = as.character( object.id ), ceo_person_ids = trimws( as.character( ceo_person_ids ) ) ) ]
  d <- data.table::as.data.table( x )
  d[ , .r := .I ]
  oid <- as.character( d$object.id ); pid <- as.character( d$person.id )
  pay <- suppressWarnings( as.numeric( d$tot.comp ) ); pay[ is.na(pay) ] <- 0
  bad <- character(0)
  for( i in seq_len( nrow(dec) ) )
  {
    rows <- which( oid == dec$object.id[i] )
    if( ! length( rows ) ) { bad <- c( bad, dec$object.id[i] ); next }
    ids <- if( toupper( dec$ceo_person_ids[i] ) %in% c( "NONE", "" ) ) character(0) else
             trimws( strsplit( dec$ceo_person_ids[i], ";" )[[1]] )
    miss <- setdiff( ids, pid[rows] )
    if( length( miss ) ) bad <- c( bad, paste0( dec$object.id[i], ":", miss ) )
    ids <- intersect( ids, pid[rows] )
    new  <- rows[ pid[rows] %in% ids ]
    gone <- rows[ d$role.final[rows] %in% "CEO" & ! pid[rows] %in% ids ]
    if( length( gone ) )
    {
      paid <- pay[gone] > 0
      d$role.final[gone] <- ifelse( paid, "OFFICER", "BOARD" )
      d$role.ceo[gone]   <- NA_character_
      if( "role.board" %in% names(d) ) d$role.board[gone] <- ifelse( paid, NA_character_, "MEMBER" )
    }
    if( length( new ) )
    {
      d$role.final[new] <- "CEO"
      d$role.ceo[new]   <- "reviewed"
      if( "role.board" %in% names(d) ) d$role.board[new] <- NA_character_
    }
    if( "org.ceo.confidence" %in% names(d) ) d$org.ceo.confidence[rows] <- "reviewed"
    if( "org.ceo.review" %in% names(d) ) d$org.ceo.review[rows] <- as.character( dec$note[i] )
  }
  if( length( bad ) )
    warning( "skipped ids not in x: ", paste( utils::head( bad, 10 ), collapse = ", " ),
             if( length( bad ) > 10 ) sprintf( " (and %d more)", length( bad ) - 10 ) else "" )
  d[ , .r := NULL ]
  as.data.frame( d )
}
