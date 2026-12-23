# Differentiate raw measurements, speaker means and equal-speaker summaries.
.make_vowel_summary <- function(d,normalized=FALSE,level=.95) {
  .flag(normalized)
  check_vowels(d)
  x <- .clean(d)
  if (normalized) x <- normalize_vowels(x)
  x$xx <- if (normalized) x$F2z else x$F2
  x$yy <- if (normalized) x$F1z else x$F1
  a <- .by(x,c("vowel","speaker_id"),function(q)
    data.frame(tokens=nrow(q),F2_mean=mean(q$xx),F1_mean=mean(q$yy)))
  z <- .by(a,"vowel",function(q){
    i <- .unit_ci(q$F2_mean,level)
    j <- .unit_ci(q$F1_mean,level)
    data.frame(speakers=i$n,F2_mean=i$estimate,F1_mean=j$estimate,
        F2_low=i$lower,F2_high=i$upper,F1_low=j$lower,F1_high=j$upper,
        level=level,unit=if(normalized)"speaker z-score" else "Hz")
  })
  list(centres=z,speakers=a)
}
.draw_vowel_summary <- function(t) {
  z <- t$centres
  ggplot2::ggplot(z,ggplot2::aes(F2_mean,F1_mean,colour=vowel))+
    ggplot2::geom_point(data=t$speakers,alpha=.55,size=1.9)+
    ggplot2::geom_segment(ggplot2::aes(x=F2_low,xend=F2_high,yend=F1_mean),linewidth=.8,na.rm=TRUE)+
    ggplot2::geom_segment(ggplot2::aes(y=F1_low,yend=F1_high,xend=F2_mean),linewidth=.8,na.rm=TRUE)+
    ggplot2::geom_point(shape=21,size=3,fill="white")+
    ggplot2::geom_text(ggplot2::aes(label=vowel),vjust=-1.25,fontface="bold")+
    ggplot2::scale_x_reverse(expand=ggplot2::expansion(mult=.15))+
    ggplot2::scale_y_reverse(expand=ggplot2::expansion(mult=.19))+
    .course_scale(ggplot2::scale_colour_manual(values=.palette(z$vowel),guide="none"),"nominal")+
    ggplot2::labs(x=paste0("F2 (",z$unit[1],")"),y=paste0("F1 (",z$unit[1],")"),
        caption=paste("Dots: speaker means. Crosses:",.percent(z$level[1]),"axis-wise t intervals."))+.fig()
}
.make_f0 <- function(d,unit="Hz",reference=100,view="speaker",level=.95) {
  .pick(unit,c("Hz","semitones"))
  .pick(view,c("speaker","items","mean"))
  .num(reference,.01,10000,FALSE)
  keys <- c("speaker_id","condition","item_id","time_norm")
  x <- .nums(d,"time_norm",0,1)
  .unique_key(x,keys)
  .cols(x,"F0")
  freq <- suppressWarnings(as.numeric(x$F0))
  if (any(!is.na(x$F0) & (!is.finite(freq) | freq<0))) stop("F0 must be positive Hz, zero or missing")
  x$F0 <- freq
  x$index <- match(x$time_norm,sort(unique(x$time_norm)))
  voiced <- is.finite(freq) & freq>0
  keep <- x[voiced,]
  if (!nrow(keep)) stop("No voiced F0 measurements")
  keep$value <- if(unit=="Hz") keep$F0 else 12*log2(keep$F0/reference)
  a <- .by(keep,c("speaker_id","condition","time_norm","index"),
           function(q)data.frame(value=mean(q$value),items=nrow(q)))
  s <- .by(a,c("condition","time_norm","index"),function(q).unit_ci(q$value,level))
  paths <- function(z,id) {
    z <- z[order(id,z$index),]
    id <- sort(id)
    z$line_id <- cumsum(c(TRUE,diff(id)!=0 | diff(z$index)>1))
    .clean(z)
  }
  s <- paths(s,.id(s$condition))
  a <- paths(a,.pair_id(a$speaker_id,a$condition))
  keep <- paths(keep,.pair_id(.pair_id(keep$speaker_id,keep$condition),keep$item_id))
  list(trajectory=s,speakers=a,measurements=keep,
       audit=data.frame(total=nrow(x),voiced=sum(voiced),unvoiced=sum(!voiced),
           unit=unit,reference=reference,view=view))
}
.lineable <- function(z) z[duplicated(z$line_id) | duplicated(z$line_id,fromLast=TRUE),,drop=FALSE]
.draw_f0 <- function(t) {
  a <- t$audit
  z <- t$trajectory
  thin <- if (a$view=="items") t$measurements else t$speakers
  p <- ggplot2::ggplot(z,ggplot2::aes(time_norm,estimate))+
    ggplot2::facet_wrap(~condition)
  if (a$view=="mean") {
    ci <- z
    ci$line_id <- cumsum(c(TRUE,diff(z$line_id)!=0 |
                      utils::head(z$n,-1)<2 | utils::tail(z$n,-1)<2))
    p <- p+ggplot2::geom_ribbon(data=.lineable(ci),
             ggplot2::aes(ymin=lower,ymax=upper,group=line_id),fill="#B4D8F0",alpha=.7,na.rm=TRUE)
  } else {
    p <- p+ggplot2::geom_line(data=.lineable(thin),ggplot2::aes(y=value,group=line_id),
                                  linewidth=.4,colour="#8297A8",alpha=.6)+
      ggplot2::geom_point(data=thin,ggplot2::aes(y=value),size=.5,colour="#8297A8",alpha=.55)
  }
  p+ggplot2::geom_line(data=.lineable(z),ggplot2::aes(group=line_id),colour=.blue,linewidth=1.05)+
    ggplot2::geom_point(size=1.4,colour=.blue)+
    ggplot2::scale_x_continuous(labels=.percent,limits=c(0,1))+
    ggplot2::labs(x="Normalised time",
       y=if(a$unit=="Hz") "F0 (Hz)" else paste("F0 (semitones re",a$reference,"Hz)"),
       caption=paste("Blue: equal-speaker mean.",
         switch(a$view,items="Grey: individual tokens.",speaker="Grey: speaker means.",
                mean=paste("Band:",.percent(z$level[1]),"pointwise t intervals."))))+.fig()
}
.make_duration <- function(d,level=.95) {
  x <- .nums(d,"duration_ms",.Machine$double.xmin)
  .unique_key(x,c("speaker_id","item_id","condition"))
  m <- .by(x,c("condition","speaker_id"),function(q)
       data.frame(ms=mean(q$duration_ms),items=nrow(q)))
  a <- .by(m,"condition",function(q).unit_ci(q$ms,level))
  list(intervals=a,speakers=m,measurements=x)
}
.draw_duration <- function(t) {
  z <- t$intervals
  ggplot2::ggplot(t$measurements,ggplot2::aes(condition,duration_ms))+
    ggplot2::geom_boxplot(outlier.shape=NA,width=.31,colour="#748695",fill="#EEF2F6")+
    ggplot2::geom_point(size=1.25,alpha=.55,position=ggplot2::position_jitter(width=.13,height=0,seed=41),
                        colour="#758C9F")+
    ggplot2::geom_point(data=t$speakers,ggplot2::aes(y=ms),colour=.blue,size=2.3,
                        position=ggplot2::position_nudge(x=.21))+
    ggplot2::geom_pointrange(data=z,ggplot2::aes(y=estimate,ymin=lower,ymax=upper),
                       colour=.orange,na.rm=TRUE,position=ggplot2::position_nudge(x=.36))+
    ggplot2::labs(x="Condition",y="Duration (ms)",
       caption=paste0("Grey: tokens. Blue: speakers. Orange: speaker mean and ",.percent(z$level[1])," t interval."))+.fig()
}
.make_rt_dist <- function(d,lower=200,upper=2000,log_axis=FALSE,bins=16L) {
  .flag(log_axis)
  .num(bins,4,100)
  x <- rt_summary(d,lower,upper)
  if (!nrow(x$filtered)) stop("No retained trials")
  a <- x$audit
  a$log_axis <- log_axis
  a$bins <- bins
  list(filtered=x$filtered,audit=a,by_participant=x$by_participant)
}
.draw_rt_dist <- function(t) {
  a <- t$audit
  p <- ggplot2::ggplot(t$filtered,ggplot2::aes(rt_ms))+
    ggplot2::geom_histogram(bins=a$bins,colour="white",fill=.blue)+
    ggplot2::facet_wrap(~condition)+
    ggplot2::labs(x=if(a$log_axis)"RT (ms, log scale)" else "RT (ms)",y="Correct trials",
       caption=sprintf("Kept %d/%d trials within %g to %g ms. Excluded %d errors and %d outside limits.",
           a$retained,a$total,a$lower,a$upper,a$incorrect,a$correct_outside))+.fig()
  if (a$log_axis) p <- p+ggplot2::scale_x_log10()
  p
}
.make_accuracy <- function(d,level=.95) {
  x <- .nums(d,"correct",0,1,TRUE)
  require_cols(x,c("condition","participant_id"))
  m <- .by(x,c("condition","participant_id"),function(q)
    data.frame(hits=sum(q$correct),total=nrow(q),rate=mean(q$correct)))
  s <- .by(m,"condition",function(q)
    cbind(data.frame(hits=sum(q$hits),total=sum(q$total)),.unit_ci(q$rate,level)))
  # A zero empirical spread cannot establish a zero-width uncertainty interval.
  flat <- !is.na(s$lower) & s$lower == s$upper
  s$upper[flat] <- s$lower[flat] <- NA_real_
  s$group <- s$condition
  s$rate <- s$estimate
  list(intervals=s,participants=m)
}
.make_variants <- function(d,level=.95) {
  .unique_key(d,"group")
  a <- .nums(d,c("hits","total"),0,Inf,TRUE)
  list(intervals=cbind(a[c("group","hits","total")],.score_ci(a$hits,a$total,level)))
}
.draw_rates <- function(t,accuracy=FALSE) {
  z <- t$intervals
  z$label <- paste0(z$group,"  (",z$hits,"/",z$total,")")
  z$label <- factor(z$label,levels=rev(z$label))
  cap <- if(accuracy) paste("Equal-participant means and",.percent(z$level[1]),
        "t intervals where estimable. Trial counts in brackets.") else
      paste(.percent(z$level[1]),"Wilson intervals, assuming independent binary outcomes.")
  p <- ggplot2::ggplot(z,ggplot2::aes(rate,label))+
    ggplot2::geom_segment(ggplot2::aes(x=lower,xend=upper,yend=label),linewidth=.8,colour=.blue,na.rm=TRUE)+
    ggplot2::geom_point(colour=.orange,size=3)+
    ggplot2::scale_x_continuous(labels=.percent)+
    ggplot2::labs(x=if(accuracy)"Participant accuracy" else "Variant share",y=NULL,caption=cap)+.fig()
  p+ggplot2::expand_limits(x=c(0,1))
}
.draw_accuracy <- function(t) .draw_rates(t,TRUE)
.draw_variants <- function(t) .draw_rates(t)
.make_likert <- function(d,points=5L,mode="diverging") {
  .num(points,3,9)
  .pick(mode,c("diverging","stacked"))
  .unique_key(d,c("respondent_id","item"))
  .cols(d,"response")
  a <- .clean(d)
  x <- suppressWarnings(as.numeric(a$response))
  if(any(!.blank(a$response) & (!is.finite(x)|x%%1!=0|x<1|x>points)))
    stop("Responses must be integers from 1 to points, or missing")
  a$response <- x
  z <- .by(a,"item",function(q){
    n <- tabulate(q$response,points)
    if (!sum(n)) stop("Item has no responses: ",q$item[1])
    prop <- n/sum(n)
    lev <- seq_len(points)
    off <- if(mode=="diverging") sum(prop[lev<(points+1)/2])+
        .5*sum(prop[lev==(points+1)/2]) else 0
    data.frame(category=lev,n=n,proportion=prop,valid=sum(n),missing=nrow(q)-sum(n),
               start=cumsum(prop)-prop-off,end=cumsum(prop)-off,mode=mode)
  })
  list(distribution=z)
}
.draw_likert <- function(t) {
  z <- t$distribution
  a <- z[!duplicated(z$item),]
  z$y <- length(a$item)-match(z$item,a$item)+1
  z$level <- factor(z$category)
  colours <- grDevices::colorRampPalette(c("#BA4612","#F7D9AC","#E4E9EC","#88BCD8","#185890"))(max(z$category))
  p <- ggplot2::ggplot(z)+ggplot2::geom_rect(ggplot2::aes(xmin=start,xmax=end,
       ymin=y-.34,ymax=y+.34,fill=level),colour="white",linewidth=.15)+
    ggplot2::scale_fill_manual(values=colours)+
    ggplot2::scale_x_continuous(labels=function(x).percent(abs(x)))+
    ggplot2::scale_y_continuous(breaks=rev(seq_len(nrow(a))),
        labels=paste0(a$item,"\n",a$valid," valid, ",a$missing," missing"))+
    ggplot2::labs(x="Share of valid responses",y=NULL,fill="Rating")+.fig()
  if(z$mode[1]=="diverging") p <- p+ggplot2::geom_vline(xintercept=0,linewidth=.3)
  p
}
