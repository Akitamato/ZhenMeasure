# Frozen R08 experimental break definition, applied before phenotype inspection.
# Weights are grams. Anchors and persistence are counted in distinct weighed days.
.detect_weight_gaps <- function(raw_records, config) {
  stopifnot(all(c("animal_id","record_date","weight_time","weight_g") %in% names(raw_records)))
  w <- unique(raw_records[is.finite(weight_g) & weight_g > 0 & !is.na(weight_time),
      .(animal_id, record_date=as.Date(record_date), weight_time, weight_g)])
  days <- w[, .(g=median(weight_g), spread=max(weight_g)-min(weight_g),
                n_times=data.table::uniqueN(weight_time)), by=.(animal_id, record_date)]
  data.table::setorder(days,animal_id,record_date)
  empty <- days[0,.(animal_id,left_date=record_date,right_date=record_date,
                    status=character(),reason=character(),change_g=numeric())]
  parts <- list()
  for (id in unique(days$animal_id)) {
    z <- days[animal_id==id]
    n <- nrow(z)
    if (n < 2L) next
    delta <- diff(z$g)
    candidates <- which(abs(delta)>=20000 & as.numeric(diff(z$record_date)) <= 4)
    for (i in candidates) {
      left <- z[seq.int(max(1L,i-2L),i)]
      right <- z[seq.int(i+1L,min(n,i+3L))]
      supported <- nrow(left)==3L && nrow(right)==3L &&
        diff(range(left$record_date))<=7 && diff(range(right$record_date))<=7 &&
        diff(range(left$g))<=6000 && diff(range(right$g))<=6000 &&
        all(c(left$spread,right$spread)<=6000) &&
        abs(median(right$g)-median(left$g))>=20000 &&
        sign(median(right$g)-median(left$g))==sign(delta[i])
      parts[[length(parts)+1L]] <- data.table::data.table(animal_id=id,left_date=z$record_date[i],
          right_date=z$record_date[i+1L],status=if(supported) "confirmed" else "suspect",
          reason=if(supported) "persistent_shift" else "insufficient_or_conflicting_support",
          change_g=delta[i])
    }
  }
  ans <- if(length(parts)) data.table::rbindlist(parts) else empty
  # Secondary warnings have no effect on segmentation. We store aggregate examples privately.
  discord <- days[spread>=20000,.(animal_id,record_date,reason="within_day_conflict")]
  runs <- days[,.(record_date,g,run=data.table::rleid(g)),by=animal_id]
  repeated <- runs[,.(record_date=min(record_date),last=max(record_date),n=.N),by=.(animal_id,run)]
  plateaus <- repeated[n>=3 & as.numeric(last-record_date)<=7,.(animal_id,record_date,reason="repeated_daily_weight")]
  data.table::setattr(ans,"qc_warnings",data.table::rbindlist(list(discord,plateaus)))
  ans[, raw_status := status]
  ans
}

# A finite value needs affirmative provenance before it counts as measured.
.weight_provenance <- function(daily_records) {
  finite <- is.finite(daily_records$daily_weight_g)
  tag <- daily_records[["weight_source"]]
  if (is.null(tag)) tag <- rep(NA_character_, length(finite))
  flag <- daily_records[["is_imputed_wt"]]
  source <- ifelse(finite, "unknown", "missing")
  source[!finite & tag %in% "blocked"] <- "blocked"
  observed <- if (is.null(flag)) tag %in% "observed" else flag %in% FALSE & (is.na(tag) | tag %in% "observed")
  source[finite & observed] <- "observed"
  if (!is.null(flag)) source[finite & flag %in% TRUE] <- "imputed"
  method <- finite & tag %in% c("shared_kalman", "kalman", "linear", "imputed")
  source[method] <- as.character(tag[method])
  source
}

.weight_imputation_flag <- function(source) {
  flag <- source %in% c("shared_kalman", "kalman", "linear", "imputed")
  flag[source == "unknown"] <- NA
  flag
}

# Candidate controls: frozen R08 alert and R10 continuity criteria, grams/days.
.review_weight_gaps <- function(daily_records, gaps, config) {
  ans <- data.table::copy(gaps)
  if (!"raw_status" %in% names(ans)) ans[, raw_status := status]
  ans[, `:=`(status = "insufficient", reached = FALSE,
    anchor_left = as.Date(NA), anchor_right = as.Date(NA),
    left_days = 0L, right_days = 0L, gap_days = NA_real_,
    slope_left = NA_real_, slope_right = NA_real_, mid_offset_kg = NA_real_,
    error_kg = NA_real_, tolerance_kg = NA_real_)]
  dt <- data.table::as.data.table(daily_records)
  measured <- .weight_provenance(dt) == "observed"
  p <- config$national_standard$weight_gap_criteria
  fit <- function(z) {
    if(nrow(z)<p$fit_days || diff(range(z$x))<p$fit_span_days) return(NULL)
    b <- stats::median(utils::combn(seq_len(nrow(z)),2,function(k) diff(z$y[k])/diff(z$x[k])))
    a <- stats::median(z$y-b*z$x)
    list(a=a,b=b,s=stats::mad(z$y-a-b*z$x))
  }
  for (j in seq_len(nrow(ans))) {
    e <- ans[j]; aid <- e$animal_id
    if(!aid %in% dt$animal_id) next
    ans$reached[j] <- TRUE
    if(e$raw_status != "confirmed") {ans$status[j] <- "alert_only"; next}
    dd <- dt[which(dt$animal_id == aid & measured),
      .(x=as.numeric(record_date), y=daily_weight_g/1000)][order(x)]
    dd <- dd[,.(y=stats::median(y)),by=x][order(x)]
    left <- dd[x<=as.numeric(e$left_date)]; right <- dd[x>=as.numeric(e$right_date)]
    x0 <- if(nrow(left)) max(left$x) else NA_real_
    x1 <- if(nrow(right)) min(right$x) else NA_real_
    ans$anchor_left[j] <- as.Date(x0,origin="1970-01-01")
    ans$anchor_right[j] <- as.Date(x1,origin="1970-01-01")
    lo <- tail(left[x>=x0-p$support_span_days],p$support_days)
    hi <- head(right[x<=x1+p$support_span_days],p$support_days)
    prev <- ans[which(ans$animal_id==aid & ans$raw_status=="confirmed" & ans$right_date<=e$left_date)]
    next_ev <- ans[which(ans$animal_id==aid & ans$raw_status=="confirmed" & ans$left_date>=e$right_date)]
    if(nrow(prev)) lo <- lo[x>=max(as.numeric(prev$right_date))]
    if(nrow(next_ev)) hi <- hi[x<=min(as.numeric(next_ev$left_date))]
    f <- fit(lo); g <- fit(hi); gap <- x1-x0
    ans$left_days[j] <- nrow(lo); ans$right_days[j] <- nrow(hi); ans$gap_days[j] <- gap
    if(!is.finite(gap) || gap<=0 || gap>p$max_gap_days || is.null(f) || is.null(g)) next
    delta <- right$y[1]-tail(left$y,1); mid <- (x0+x1)/2
    disc <- (g$a+g$b*mid)-(f$a+f$b*mid)
    residual <- delta-(f$b+g$b)*gap/2
    err <- max(abs(disc),abs(residual)); tol <- max(p$tolerance_kg,p$mad_multiplier*max(f$s,g$s))
    ans$slope_left[j] <- f$b; ans$slope_right[j] <- g$b
    ans$mid_offset_kg[j] <- disc; ans$error_kg[j] <- err; ans$tolerance_kg[j] <- tol
    if(err<=tol && delta/gap>=p$gain_min && delta/gap<=p$gain_max) ans$status[j] <- "connect"
    else if(abs(disc)>=max(p$offset_kg,2*tol) && abs(residual)>=max(p$offset_kg,2*tol) && sign(disc)==sign(residual)) ans$status[j] <- "offset"
  }
  ans
}

.impute_weight_guarded <- function(daily_records, config, gaps) {
  if(is.null(gaps)) stop("weight_gap_control requires raw gap evidence; use run_zhen_measure or attach weight_gap_audit",call.=FALSE)
  if(!all(c("raw_status","status","reached") %in% names(gaps))) stop("weight_gap_audit must be reviewed after daily QC",call.=FALSE)
  before <- data.table::as.data.table(data.table::copy(daily_records))
  if(anyDuplicated(before[,.(animal_id,record_date)])) stop("Weight gap control requires unique animal/date rows",call.=FALSE)
  cfg <- config; cfg$national_standard$weight_gap_control <- FALSE
  cfg$national_standard$weight_source_tracking <- TRUE
  ans <- .impute_weight_national(before,cfg)
  ans[,weight_gap_status := "none"]
  cuts_all <- gaps[raw_status=="confirmed" & reached %in% TRUE & status %in% c("offset","insufficient")]
  for(aid in unique(cuts_all$animal_id)) {
    cuts <- cuts_all[which(cuts_all$animal_id==aid)][order(right_date)]
    sub <- before[which(before$animal_id==aid)][order(record_date)]
    idx <- which(ans$animal_id==aid); idx <- idx[match(sub$record_date,ans$record_date[idx])]
    seg <- findInterval(as.numeric(sub$record_date),as.numeric(cuts$right_date))
    value <- sub$daily_weight_g
    source <- .weight_provenance(sub)
    source[!is.finite(value)] <- "blocked"
    filled <- .weight_imputation_flag(source)
    for(s in unique(seg)) {
      rr <- which(seg==s); obs <- rr[source[rr] == "observed"]
      if(!length(obs)) next
      if(s>0) rr <- rr[rr>=min(obs)]
      if(s<nrow(cuts)) rr <- rr[rr<=max(obs) & sub$record_date[rr]<=cuts$left_date[s+1L]]
      if(!length(rr)) next
      z <- .impute_weight_national(sub[rr],cfg)
      value[rr] <- z$daily_weight_g; source[rr] <- z$weight_source
      filled[rr] <- z$is_imputed_wt
    }
    data.table::set(ans,idx,"daily_weight_g",value)
    data.table::set(ans,idx,"is_imputed_wt",filled)
    data.table::set(ans,idx,"weight_source",source)
  }
  # Blocking classifications take precedence where several alerts overlap.
  priority <- c(connect=1L, insufficient=2L,offset=3L)
  ordered <- gaps[which(gaps$reached %in% TRUE & gaps$status %in% names(priority))]
  if(nrow(ordered)) ordered <- ordered[order(priority[status])]
  for(j in seq_len(nrow(ordered))) {
    e <- ordered[j]; l <- if(is.na(e$anchor_left)) e$left_date else e$anchor_left
    r <- if(is.na(e$anchor_right)) e$right_date else e$anchor_right
    ix <- which(ans$animal_id==e$animal_id & ans$record_date>=l & ans$record_date<=r)
    data.table::set(ans,ix,"weight_gap_status",rep(e$status,length(ix)))
  }
  data.table::setattr(ans,"weight_gap_audit",gaps)
  ans
}
