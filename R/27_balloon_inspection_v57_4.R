# v57.4 -- per-session DATA EVIDENCE inspector, never a completion inference.
# Uses raw survey answers and only UUID-matched BALLOON_RESULT logs. Source data untouched.

bart574_str <- function(x) {
  a <- as.character(x)
  if(!length(a) || is.na(a[1]) || !nzchar(trimws(a[1]))) return(NA_character_)
  trimws(a[1])
}
bart574_numeric <- function(x) {
  y <- suppressWarnings(as.numeric(x))
  if(length(y)!=1L || !is.finite(y)) return(NA_real_)
  y
}
bart574_color_templates <- function(cfg) {
  src <- cfg$experiment$source %||% list()
  cc <- as.character(unlist(cfg$experiment$design$condition_names %||% c('red','gray')))
  m <- src$templates %||% list()
  setNames(lapply(cc,function(color) {
    x <- as.character(unlist(m[[color]] %||% character()))
    if(!length(x)) x <- paste0(toupper(substr(color,1,1)),"%02d_intended_pumps")
    x
  }),cc)
}

bart574_source_uuid <- function(opts,row) {
  flow <- opts$pre$flow
  i <- match(as.integer(row),as.integer(flow$row_in_source))
  if(is.na(i))return(NA_character_)
  a <- get_uuid(as.character(flow$source_id[i]))
  if(!length(a))NA_character_ else a[1]
}

bart574_survey_targets <- function(opts,row) {
  src <- opts$source_raw
  flow <- opts$pre$flow
  i <- match(as.integer(row),as.integer(flow$row_in_source))
  if(is.na(i) || i<1L || i>nrow(src))stop('Unknown source row in balloon inspector')
  cfg <- opts$cfg
  colors <- bart574_color_templates(cfg)
  n <- suppressWarnings(as.integer(cfg$experiment$design$trials_per_condition %||% NA_integer_))
  if(!is.finite(n) || n<1L || n>1000L)return(data.frame())
  minp<-bart574_numeric(cfg$experiment$design$min_target %||% 1)
  maxp<-bart574_numeric(cfg$experiment$design$max_target %||% Inf)
  if(is.na(maxp))maxp<-Inf
  out<-vector('list',length(colors)*n);k<-0L
  for (col in names(colors)) for (j in seq_len(n)) {
    candidates<-vapply(colors[[col]], function(fmt) {
      if(!grepl('%',fmt,fixed=TRUE))return(fmt)
      tryCatch(sprintf(fmt,j),error=function(e)'')
    },character(1))
    found<-candidates[candidates %in% names(src)]
    observed<-if(length(found))bart574_str(src[[found[1]]][i])else NA_character_
    number<-bart574_numeric(observed)
    ok<-!is.na(number) && number==floor(number) && number>=minp && number<=maxp
    k<-k+1L;out[[k]]<-data.frame(condition=col,trial=j,
      source_field=if(length(found))found[1]else NA_character_,
      original_text=observed,target=number,present=!is.na(observed),
      valid=isTRUE(ok),stringsAsFactors=FALSE)
  }
  d<-do.call(rbind,out)
  # Long format: the trial rows (not a generated placeholder) can provide targets.
  if(!any(d$source_field %in% names(src),na.rm=TRUE) &&
     is.data.frame(opts$pre$trials) && nrow(opts$pre$trials)) {
    tr<-opts$pre$trials
    if(all(c('source_row','condition','trial') %in% names(tr))) {
      tr<-tr[tr$source_row==row,,drop=FALSE]
      val_col<-if('response' %in% names(tr))'response' else if('intended_pumps' %in% names(tr))'intended_pumps' else NA_character_
      if(!is.na(val_col))for(j in seq_len(nrow(d))) {
        z<-which(as.character(tr$condition)==as.character(d$condition[j]) & as.numeric(tr$trial)==d$trial[j])
        if(length(z)==1L) {
          entry<-bart574_str(tr[[val_col]][z]);number<-bart574_numeric(entry)
          d$original_text[j]<-entry;d$target[j]<-number;d$present[j]<-!is.na(entry)
          d$valid[j]<-is.finite(number) && number==floor(number) && number>=minp && number<=maxp
          d$source_field[j]<-val_col
        }
      }
    }
  }
  d
}

bart574_matched_logs <- function(opts,row) {
  logs<-opts$inspection_logs
  if(!is.data.frame(logs) || !nrow(logs) || !'uuid' %in% names(logs))return(data.frame())
  uuid<-bart574_source_uuid(opts,row)
  if(is.na(uuid))return(data.frame())
  d<-logs[!is.na(logs$uuid) & tolower(as.character(logs$uuid))==tolower(uuid),,drop=FALSE]
  if(!nrow(d))return(d)
  # Explicitly reject entries with missing condition/trial identifiers.
  if(!'condition' %in% names(d))d$condition<-NA_character_
  if(!'trial' %in% names(d))d$trial<-NA_real_
  d$trial<-suppressWarnings(as.integer(as.character(d$trial)))
  d
}

bart574_evidence <- function(opts,row) {
  d<-bart574_survey_targets(opts,row)
  logs<-bart574_matched_logs(opts,row)
  found<-if(nrow(d))sum(d$present)else 0L
  valid<-if(nrow(d))sum(d$valid)else 0L
  log_unique<-if(nrow(logs))nrow(unique(logs[!is.na(logs$condition)&!is.na(logs$trial),
    c('condition','trial'),drop=FALSE])) else 0L
  list(survey=d,logs=logs,survey_filled=as.integer(found),survey_valid=as.integer(valid),
       log_events=as.integer(nrow(logs)),log_unique=as.integer(log_unique),
       planned=as.integer(nrow(d)),uuid=bart574_source_uuid(opts,row))
}

# Override the v57 display count. Never count scaffolded trial placeholders as responses.
bart57_row_trial_count <- function(opts,row) {
  e<-bart574_evidence(opts,row)
  if(e$log_unique>0L)return(e$log_unique)
  e$survey_valid
}

bart574_summary_values <- function(x) {
  y<-suppressWarnings(as.numeric(x));y<-y[is.finite(y)]
  if(!length(y))return('none')
  paste0('mean ',format(mean(y),digits=7,trim=TRUE),
         ', range ',format(min(y),trim=TRUE),' to ',format(max(y),trim=TRUE),
         ', distinct ',length(unique(y)),'/',length(y))
}

bart574_show_task_evidence <- function(opts,row) {
  e<-bart574_evidence(opts,row)
  src<-opts$source_raw;ii<-match(row,opts$pre$flow$row_in_source)
  cat('\nACTUAL BALLOON DATA (NOT EXPECTED TRIAL SLOTS):\n')
  if(nrow(e$survey)) {
    for(col in unique(e$survey$condition)) {
      q<-e$survey[e$survey$condition==col,,drop=FALSE]
      cat(sprintf('  %-7s %2d/%d populated, %2d valid | %s\n',
        toupper(col),sum(q$present),nrow(q),sum(q$valid),bart574_summary_values(q$target[q$valid])))
    }
  }else cat('  No configured survey target columns for this source format.\n')
  cat('  Matched BALLOON_RESULT events:',e$log_events,
      '| distinct valid condition/trial pairs:',e$log_unique,'\n')
  if(e$log_events>e$log_unique)cat('  WARNING: Some log events are duplicated or lack a usable trial identifier.\n')
  if(e$survey_valid==0L && e$log_unique==0L)
    cat('  NO RECORDED BALLOON RESPONSES in these sources. This does NOT prove the participant never started elsewhere.\n')
  if(e$survey_valid>0L && e$log_unique==0L)
    cat('  Survey targets exist, but no matching experiment events are available in this input.\n')
  if('embedded_bart' %in% names(src))cat('  PsyToolkit embedded experiment reference:',
     if(is.na(bart574_str(src$embedded_bart[ii])))'(blank)'else 'present','\n')
  check <- c('eligibility_age','eligibility_color','brightness_confirm','completed_honestly')
  check<-check[check %in% names(src)]
  if(length(check)) {
    cat('  Screening/honesty codes:')
    for(k in check)cat(' ',k,'=',if(is.na(bart574_str(src[[k]][ii])))'(blank)' else bart574_str(src[[k]][ii]),sep='')
    cat('\n')
  }
  if(nrow(e$logs)) {
    target <- if('intended_pumps' %in% names(e$logs))suppressWarnings(as.numeric(e$logs$intended_pumps))else numeric()
    if(length(target))cat('  Logged intended targets:',bart574_summary_values(target),'\n')
    if('decision_ms' %in% names(e$logs)) {
      rt<-suppressWarnings(as.numeric(e$logs$decision_ms));rt<-rt[is.finite(rt)]
      if(length(rt))cat('  Decision timing (ms): median',stats::median(rt),
        '| min',min(rt),'| max',max(rt),'\n')
    }
    if('burst_flag' %in% names(e$logs)) {
      burst<-suppressWarnings(as.integer(e$logs$burst_flag));
      cat('  Logged explosions:',sum(burst==1L,na.rm=TRUE),'/',sum(!is.na(burst)),'\n')
    }
  }
  cat('  [D] Details will show 10 balloon numbers at a time.\n')
  invisible(e)
}

bart574_details_page <- function(e,opts,page=1L,page_size=10L) {
  d<-e$survey
  if(!nrow(d)) {cat('No mapped balloon columns. Inspect original source and experiment.yml.\n');return(invisible(NULL))}
  maxtrial<-max(d$trial)
  first<-(page-1L)*page_size+1L;last<-min(maxtrial,page*page_size)
  if(first>last)return(invisible(NULL))
  logs<-e$logs
  cols<-names(bart574_color_templates(opts$cfg))
  view<-data.frame(Trial=seq.int(first,last),stringsAsFactors=FALSE)
  for(col in cols) {
    subset<-d[d$condition==col & d$trial %in% view$Trial,,drop=FALSE]
    ix<-match(view$Trial,subset$trial)
    nm<-paste0(toupper(substr(col,1,1)),'_Target')
    vals<-subset$original_text[ix];vals[is.na(vals)|!nzchar(vals)]<-'-'
    view[[nm]]<-vals
  }
  if(nrow(logs))for(col in cols) {
    sub<-logs[as.character(logs$condition)==col,,drop=FALSE]
    idx<-match(view$Trial,sub$trial)
    key<-toupper(substr(col,1,1))
    for(entry in c('intended_pumps','burst_flag','decision_ms')) {
      if(!entry %in% names(logs))next
      suffix<-switch(entry,intended_pumps='LogTarget',burst_flag='Burst',decision_ms='TimeMs')
      v<-as.character(sub[[entry]][idx]);v[is.na(v)|!nzchar(v)]<-'-'
      view[[paste0(key,'_',suffix)]]<-v
    }
  }
  cat('\nBALLOON TARGETS',first,' to ',last,'of',maxtrial,' (- = missing; values are original responses)\n')
  print(view,row.names=FALSE,right=FALSE)
  cat('Target columns come from survey export; log columns require matching session UUID.\n')
  invisible(view)
}

bart574_browse_balloon_details <- function(opts,row) {
  e<-bart574_evidence(opts,row)
  if(!nrow(e$survey)) {cat('No configured balloon field map. Check input adapter.\n');return(invisible(NULL))}
  pages<-ceiling(max(e$survey$trial)/10L);page<-1L
  repeat {
    cat(sprintf('\n======== SESSION ROW %s | PAGE %s / %s ========\n',row,page,pages))
    bart574_details_page(e,opts,page)
    cmd<-toupper(bart55_prompt('[N] Next  [P] Previous  [M] Back to participant: '))
    if(cmd %in% c('M','Q','0',''))break
    if(cmd=='N')page<-min(pages,page+1L)
    else if(cmd=='P')page<-max(1L,page-1L)
    else cat('Select N, P, or M.\n')
  }
  invisible(NULL)
}
