# Optional: run this AFTER the download. Choose team_analysis.csv when prompted.
# No network requests. Base R only. No changes to your original report.
team <- read.csv(file.choose(), na.strings = c("", "NA"), fileEncoding = "UTF-8",
                 colClasses = c(espn_id = "character", espn_event_id = "character"))
stopifnot(!anyDuplicated(team$ticker), all(table(team$event_ticker)==2))

# SQ1 or SQ2: same one-hour probabilities, outcomes and Brier scores as the original.
full_scored <- subset(team, sq1_included)
stopifnot(!anyDuplicated(full_scored$event_ticker), !anyNA(full_scored$probability),
          all(abs((full_scored$probability-full_scored$outcome)^2-full_scored$brier)<1e-9))
sq1 <- aggregate(brier ~ sport, full_scored, mean)
sq1$improvement_pct <- 100*(1-sq1$brier/.25)
print(sq1)

# SQ3: both contracts, one selected hourly trade per available period.
# For comparisons on the same contracts only, use subset(team, all_four_sq3).
windows <- c("168_72h","72_24h","final_24h","during_proxy")
summarize_timing <- function(x) {
  do.call(rbind,lapply(split(x,x$sport),function(d){
    do.call(rbind,lapply(windows,function(k){
      use <- !is.na(d[[paste0("price_",k)]])
      data.frame(sport=d$sport[1],window=k,contracts=sum(use),
        events=length(unique(d$event_ticker[use])),
        accuracy_pct=if(any(use)) 100*mean(d[[paste0("correct_",k)]][use]) else NA_real_,
        mean_brier=if(any(use)) mean(d[[paste0("brier_",k)]][use]) else NA_real_)
    }))
  }))
}
sq3 <- summarize_timing(team)
print(sq3)
sq3_matched <- summarize_timing(subset(team,all_four_sq3))
print(sq3_matched)

# SQ4: choose pairs with one observed favorite and one observed underdog.
# Both sides are real quotes and their prices do not have to add to exactly 1.
# For separately classifiable sides, use subset(team, sq4_classifiable) instead.
sq4 <- subset(team,sq4_paired)
if(nrow(sq4)){
  stopifnot(all(table(sq4$event_ticker)==2))
  summary_sq4 <- aggregate(cbind(probability,outcome,brier,actual_minus_predicted) ~
                              sq4_role + sq4_tier, sq4, mean)
  names(summary_sq4)[3:6] <- c("mean_probability","win_rate","mean_brier","calibration_gap")
  summary_sq4$gap_pp <- 100*summary_sq4$calibration_gap
  print(summary_sq4)
  print(table(sq4$sq4_role,sq4$sq4_tier))
}
