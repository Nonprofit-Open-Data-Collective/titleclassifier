# 00-features.R: build person-level design matrix + feature families (choice-model paradigm)
suppressMessages({ library(data.table) })
LAB <- "~/Documents/PARTVII/lab-lowband"
p <- readRDS(file.path(LAB, "cand.rds"))
setorder(p, OBJECTID, person.id)
b <- function(x) as.numeric(!is.na(x) & x)
slog <- function(x) sign(x) * log1p(abs(x))
z <- function(x) { x <- as.numeric(x); x[is.na(x)] <- 0; x }; zp <- function(x) pmax(z(x), 0)
X <- data.table(
  # title
  t_ceo=b(p$t_ceo), t_pres=b(p$t_pres), t_ed=b(p$t_ed), t_admin=b(p$t_admin), t_gm=b(p$t_gm), t_chair=b(p$t_chair),
  t_vice=b(p$t_vice), t_cfo=b(p$t_cfo), t_coo=b(p$t_coo), t_sec=b(p$t_sec), t_dir=b(p$t_dir), t_former=b(p$t_former),
  t_interim=b(p$t_interim), t_date=b(p$t_date), t_qual=b(p$t_qual), t_founder=b(p$t_founder), t_n=z(p$t_n), t_head=b(p$t_head),
  t_head_only = b(p$t_head & !p$t_chair & !p$t_vice),
  # pay
  l_own=log1p(zp(p$own)), l_rel=log1p(zp(p$rel)), l_tot=log1p(zp(p$tot)), rel_share=z(p$rel_share), shared=b(p$shared),
  paid=b(p$paid), staffish=b(p$staffish), own0=b(z(p$own)==0 & z(p$rel)==0),
  # hours
  l_hrs=log1p(pmin(z(p$hrs),100)), l_hrel=log1p(pmin(z(p$hrel),100)), ft=b(z(p$hrs)>=35), hrs_le2=b(z(p$hrs)<=2),
  # boxes
  tru=b(p$tru), off=b(p$off), box_key=b(p$key), former=b(p$former), off_only=b(p$off & !p$tru), tru_only=b(p$tru & !p$off & !p$key),
  # field (person against roster + filing size)
  own_rank1=b(p$own_rank==1), tot_rank1=b(p$tot_rank==1), rel_rank1=b(p$rel_rank==1 & z(p$rel)>0), hrs_rank1=b(p$hrs_rank==1),
  head_own_rank1=b(p$head_own_rank==1 & p$t_head), l_own_rank=log(z(p$own_rank)+1), l_tot_rank=log(z(p$tot_rank)+1),
  l_hrs_rank=log(z(p$hrs_rank)+1), own_pct=z(p$own_pct), rel_pct=z(p$rel_pct), hrs_pct=z(p$hrs_pct), own_gap=slog(z(p$own_gap))/12,
  n_head=pmin(z(p$n_head),5), n_ceo_t=pmin(z(p$n_ceo_t),4), n_ft=log1p(z(p$n_ft)), l_own_max=log1p(zp(p$own_max)),
  l_rel_max=log1p(zp(p$rel_max)), l_hrs_max=log1p(pmin(z(p$hrs_max),100)), uniq_head=b(p$t_head & p$n_head==1),
  l_n_people=log(z(p$n_people)+1), l_n_paid=log1p(z(p$n_paid)), l_n_board=log1p(z(p$n_board)), form_ez=b(p$form_ez),
  staffed=b(p$staffed), sub3=b(p$subsection=="3"),
  # panel
  ceo09_prev=b(p$ceo09_prev), ceo09_next=b(p$ceo09_next), listed_prev=b(p$listed_prev), listed_next=b(p$listed_next),
  l_tenure=log1p(pmax(z(p$tenure),0)), n_years=z(p$n_years)/15, n_ceo09_hm=log1p(pmax(z(p$n_ceo09_hm),0)),
  ceo09_both=b(p$ceo09_prev & p$ceo09_next), ceo09_any=b(p$ceo09_prev | p$ceo09_next),
  # network / Schedule R
  n990=b(p$n990), sys_exec=b(p$sys_exec), sys_top=b(p$sys_top), apex_top=b(p$apex_top),
  nr_apex=b(p$net_role=="apex"), nr_inter=b(p$net_role=="intermediate"), nr_member=b(p$net_role=="member"), nr_single=b(p$net_role=="singleton"),
  rel_pay_share=z(p$rel_pay_share), rel_pay_share_staff=z(p$rel_pay_share_staff), l_n_shared_staff=log1p(z(p$n_shared_staff)),
  l_n_shared_board=log1p(z(p$n_shared_board)), share_shared_board=z(p$share_shared_board), top_paid_by_rel=b(p$top_paid_by_rel),
  l_n_rel_only=log1p(z(p$n_rel_only)), l_sr_rel=log1p(z(p$sr_n_related)), l_sr_ctl=log1p(z(p$sr_n_controlled)),
  sr_parent=b(p$sr_position=="controls others (parent)"), sr_ctl_else=b(p$sr_position=="related, controlled elsewhere"),
  sr_rel_noctl=b(p$sr_position=="related, no control"),
  # step 09 echo
  s9=b(p$s9_pick), role_ceo=b(p$role=="CEO"), role_off=b(p$role=="OFFICER"), role_mgr=b(p$role=="MANAGER"), role_staff=b(p$role=="STAFF"),
  role_prof=b(p$role=="PROFESSIONAL"),
  path_desig=b(p$ceo_path=="designated"), path_imputed=b(p$ceo_path=="imputed"), path_coceo=b(p$ceo_path=="co-ceo"),
  path_interim=b(p$ceo_path=="interim"), path_model=b(p$ceo_path=="model"), path_parent=b(p$ceo_path=="parent"),
  lead_desig=b(p$lead=="designated"), lead_imputed=b(p$lead=="imputed"), lead_model=b(p$lead=="model"), lead_nopaid=b(p$lead=="no_paid"),
  lead_board=b(p$lead=="board_governed"), lead_parent=b(p$lead=="parent"),
  band_low=b(p$band2=="low"), band_med=b(p$band2=="medium"),
  s9_low=b(p$s9_pick & p$band2=="low"), s9_med=b(p$s9_pick & p$band2=="medium"),
  w_nopick=b(grepl("no CEO found|no paid people", p$why2)), w_payinf=b(grepl("inferred from pay", p$why2)),
  w_network=b(grepl("in a network|network member", p$why2)), w_titlenotpaid=b(grepl("not the best paid", p$why2)),
  w_several=b(grepl("several CEOs", p$why2)), w_transition=b(grepl("transition year", p$why2)),
  w_modelpath=b(grepl("model path|thesaurus", p$why2)), w_notft=b(grepl("not clearly the top", p$why2)),
  w_nbr_listed=b(grepl("listed but not named", p$why2)), w_nolocal=b(grepl("no local head", p$why2)), w_confirmed=b(grepl("confirmed by", p$why2)),
  d_desig=b(p$diag.desig), d_chair_pat=b(p$diag.chair_pattern), d_elig=b(p$diag.elig), d_rule7=b(p$diag.rule7),
  d_th_ceo=b(p$diag.th_ceo), d_th_not=b(p$diag.th_not), d_th_pick=b(p$diag.th_pick),
  d_pCEO=z(p$diag.p_CEO), d_pBOARD=z(p$diag.p_BOARD), d_pOFF=z(p$diag.p_OFFICER)
)
fam <- list(
  title = grep("^t_", names(X), value=TRUE),
  pay = c("l_own","l_rel","l_tot","rel_share","shared","paid","staffish","own0"),
  hours = c("l_hrs","l_hrel","ft","hrs_le2"),
  boxes = c("tru","off","box_key","former","off_only","tru_only"),
  field = c("own_rank1","tot_rank1","rel_rank1","hrs_rank1","head_own_rank1","l_own_rank","l_tot_rank","l_hrs_rank","own_pct","rel_pct",
            "hrs_pct","own_gap","n_head","n_ceo_t","n_ft","l_own_max","l_rel_max","l_hrs_max","uniq_head","l_n_people","l_n_paid","l_n_board",
            "form_ez","staffed","sub3"),
  panel = c("ceo09_prev","ceo09_next","listed_prev","listed_next","l_tenure","n_years","n_ceo09_hm","ceo09_both","ceo09_any"),
  network = c("n990","sys_exec","sys_top","apex_top","nr_apex","nr_inter","nr_member","nr_single","rel_pay_share","rel_pay_share_staff",
              "l_n_shared_staff","l_n_shared_board","share_shared_board","top_paid_by_rel","l_n_rel_only","l_sr_rel","l_sr_ctl","sr_parent",
              "sr_ctl_else","sr_rel_noctl"),
  echo = c("s9","role_ceo","role_off","role_mgr","role_staff","role_prof", grep("^path_|^lead_|^band_|^s9_|^w_|^d_", names(X), value=TRUE))
)
stopifnot(setequal(unlist(fam), names(X)), !anyDuplicated(unlist(fam)))
# a few person x context interactions (assigned to the family of the person-side term)
X[, `:=`(ix_head_staffed = t_head*staffed, ix_own1_head = own_rank1*t_head, ix_pres_unstaffed = t_pres*(1-staffed),
         ix_chair_paid = t_chair*paid, ix_ceo09_low = ceo09_any*band_low, ix_rel1_member = rel_rank1*(nr_member+sr_ctl_else>0))]
fam$title <- c(fam$title, "ix_head_staffed", "ix_pres_unstaffed", "ix_chair_paid")
fam$field <- c(fam$field, "ix_own1_head"); fam$panel <- c(fam$panel, "ix_ceo09_low"); fam$network <- c(fam$network, "ix_rel1_member")
# filing-level columns (constant within filing; used for the "none" option in the choice model)
filing_cols <- c("n_head","n_ceo_t","n_ft","l_own_max","l_rel_max","l_hrs_max","l_n_people","l_n_paid","l_n_board","form_ez","staffed","sub3",
  "rel_pay_share","rel_pay_share_staff","l_n_shared_staff","l_n_shared_board","share_shared_board","top_paid_by_rel","l_n_rel_only","l_sr_rel",
  "l_sr_ctl","sr_parent","sr_ctl_else","sr_rel_noctl","n990","lead_desig","lead_imputed","lead_model","lead_nopaid","lead_board","lead_parent",
  "band_low","band_med", grep("^w_", names(X), value=TRUE))
stopifnot(all(X[, lapply(.SD, function(v) uniqueN(v)), by = .(oid = p$OBJECTID), .SDcols = filing_cols][, -1] == 1))
key <- p[, .(OBJECTID, person.id, org_id, fold, l, y, band2, why2, s9_pick)]
saveRDS(list(key = key, X = as.matrix(X), fam = fam, filing_cols = filing_cols), "design.rds")
cat("rows", nrow(X), "features", ncol(X), "\n"); print(sapply(fam, length))
