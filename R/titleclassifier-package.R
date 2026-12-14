#' @keywords internal
"_PACKAGE"

#' @importFrom magrittr %>%
#' @importFrom utils capture.output head write.csv read.csv download.file
#' @importFrom datasets state.abb
#' @importFrom dplyr group_by ungroup mutate arrange filter rename bind_rows
#'   group_split sample_n n desc dense_rank
NULL

# Column names referenced inside dplyr non-standard-evaluation verbs and bare
# data-object names read from the package's lazy-loaded datasets. Declaring them
# here quiets the "no visible binding for global variable" R CMD check NOTE
# without changing behavior.
utils::globalVariables(c(
  # engineered / IRS column names
  "AT.LARGE.X", "CO.X", "DATE.X", "EIN2", "EXOFFICIO.X",
  "F9_07_COMP_DTK_AVE_HOUR_WEEK", "F9_07_COMP_DTK_AVE_HOUR_WEEK_RL",
  "F9_07_COMP_DTK_COMP_ORG", "F9_07_COMP_DTK_COMP_OTH", "F9_07_COMP_DTK_COMP_RLTD",
  "F9_07_COMP_DTK_EMPL_BEN", "F9_07_COMP_DTK_POS_FORMER_X",
  "F9_07_COMP_DTK_POS_HIGH_COMP_X", "F9_07_COMP_DTK_POS_INDIV_TRUST_X",
  "F9_07_COMP_DTK_POS_INST_TRUST_X", "F9_07_COMP_DTK_POS_KEY_EMPL_X",
  "F9_07_COMP_DTK_POS_OFF_X", "F9_07_COMP_DTK_TITLE",
  "FORMER.X", "FOUNDER.X", "FUTURE.X", "INTERIM.X", "Multiple.Titles", "NAME",
  "Num.Titles", "OBJECTID", "ORGNAME", "OUTGOING.X", "PARTIAL.X", "PERSONID",
  "REGIONAL.X", "RETURN_TYPE", "SCHED.O.X", "TAX_YEAR", "TITLE_RAW",
  "TOT.COMP", "TOT.COMP.TOT", "TOT.HOURS", "TOT.HOURS.TOT",
  "TitleTxt2", "TitleTxt3", "TitleTxt4", "TitleTxt5", "TitleTxt6", "TitleTxt7",
  "URL", "board", "board2", "c.level", "ceo", "dir.vp", "emp", "emp2",
  "hours.pct.of.max.incl.rltd", "mem", "mgr", "object.id", "pay.max",
  "pay.max.incl.rltd", "pay.pct.of.max.incl.rltd", "pay.tot", "pay.tot.incl.rltd",
  "person.id", "pres", "sec", "spec", "title.order", "title.variant",
  "tot.comp2", "tot.comp2.tot", "tot.hours2", "tot.titles", "treas", "variant", "vp",
  # lazy-loaded package data objects used by name
  "date.words", "number.words", "likely.subjects", "likely.titles",
  "possible.titles", "tinypartvii", "status.codes", "title.xwalk", "title.taxonomy"
))

# resolve_roles() (step 09) uses data.table's `:=` and `by`; the package
# imports data.table without attaching it, so it must say it is aware of it.
.datatable.aware <- TRUE

# columns and helpers named inside resolve_roles()'s data.table calls
utils::globalVariables(c(
  ":=", ".", ".I", ".N", ".row", ".pos", ".src", ".comp", ".hrs", ".paid", ".cb_tru", ".cb_off",
  ".ceo_t", ".exec", ".board_t", ".pres", ".lead", ".level", ".brole", ".interim", ".boxes",
  ".rank", ".pmin", ".primary", ".p_paid", ".p_comp", ".p_hrs", ".p_ceo_t", ".p_exec",
  ".p_board_t", ".p_lead", ".p_off", ".p_tru", ".p_pres", ".p_interim", ".desig",
  ".chair_pattern", ".elig", ".n_desig", ".any_paid", ".best", ".k", ".brole_t",
  "role.position", "role.final", "role.board", "role.ceo", "role.source",
  "role.primary", "org.leadership", "object.id", "person.id", "role.method", ".model", "i..model",
  ".comp", ".hours", ".paid", ".lvl", ".brd", ".n_people", ".n_paid", ".pay_rank", ".hrs_rank", ".pay_share",
  ".hrs_share", ".n_ceo_titles", ".n_board_titles", ".n_exec_paid", ".other_ceo_title", ".same_title",
  "tot.comp", "tot.hours", "title.standard", ".seat", ".ceo", "org.ceo.parttime", "org.volunteer",
  "org.leader.parttime", "org.board.parttime", "i.org.ceo.parttime", "i.org.volunteer",
  "i.org.leader.parttime", "i.org.board.parttime", ".nrole", "org.network.review", "i.org.network.review", "org.ceo.confidence", "org.ceo.review", "i.org.ceo.confidence", "i.org.ceo.review",
  ".name", ".title", ".hrs", ".pay", ".rpay", ".boxes", ".line", "role.primary", "org.name",
  "taxyr", "formtype", "ein", "org.ceo.review", "note", "ceo_person_ids", ".r", ".fmr", ".tmark", ".p_fmr0", ".p_tmark", ".rc", ".head_t", ".p_rc", ".p_head_t", ".parent_c", ".parent_k", ".th_ok", "trans", ".i", "pkey", "org", "yr", "ceo", "band", "why", "n_ceo", "ceo_key", "anchors", "contra", "confirm_keys", "confirm", "band1", "why1", "i.contra", "i.confirm", "i.anchors"
))
