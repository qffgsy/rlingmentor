# Positive ranks with tied counts sharing the competition rank.
.make_zipf <- function(d, by_group=TRUE, min_n=1L) {
  z <- frequency_rank(d,by_group=by_group,min_n=min_n)
  if (!nrow(z)) stop("No terms at this threshold")
  y <- .by(z,c("group","rank","n"),function(m)data.frame(types=nrow(m)))
  list(points=y,terms=z)
}
.draw_zipf <- function(t) {
  a <- t$points
  ggplot2::ggplot(a,ggplot2::aes(rank,n))+
    ggplot2::geom_point(ggplot2::aes(size=types),colour=.blue,alpha=.78)+
    ggplot2::facet_wrap(~group)+
    ggplot2::scale_x_log10()+ggplot2::scale_y_log10()+
    ggplot2::scale_size_area(max_size=7,breaks=function(x) unique(round(pretty(x,4))))+
    ggplot2::labs(x="Rank (log scale)",y="Frequency (log scale)",size="Tied types",
                  caption="Equal counts share the minimum rank. No model is fitted.")+.fig()
}
# Deterministic, width-aware row packing. All selected terms remain in the table.
.make_cloud <- function(d, limit=35L, min_n=1L, seed=42L) {
  .num(limit,1,120)
  a <- utils::head(frequency_rank(d,by_group=FALSE,min_n=min_n),limit)
  if (!nrow(a)) stop("No terms at this threshold")
  if (any(nchar(a$token,type="width")>25)) stop("Use the rank chart for long phrases")
  a$weight <- .35+.65*sqrt(a$n/max(a$n))
  widths <- (pmax(1,nchar(a$token,type="width"))*.64+.68)*a$weight
  capacity <- max(max(widths),sqrt(sum(widths)*2.1))
  x <- y <- numeric(nrow(a))
  .num(seed,0,.Machine$integer.max)
  order_in <- .rand(seed,order(-a$n,stats::runif(nrow(a))))
  line <- 1
  start <- 0
  for (j in order_in) {
    if (start>0 && start+widths[j]>capacity) {line <- line+1; start <- 0}
    y[j] <- line
    x[j] <- start+widths[j]/2
    start <- start+widths[j]
  }
  w <- stats::ave(widths,y,FUN=sum)
  a$x <- x-w/2
  a$y <- ifelse(y%%2==0,y/2,-(y-1)/2)
  a$point_size <- a$weight*min(13,110/max(w),64/line)
  a$colour <- .ochre[(rank(-a$n,ties.method="min")-1L)%%5L+1L]
  a$span <- max(w)/2
  a$seed <- seed
  list(terms=a)
}
.draw_cloud <- function(t) {
  z <- t$terms
  ggplot2::ggplot(z,ggplot2::aes(x,y,label=token,size=point_size,colour=colour))+
    ggplot2::geom_text(fontface="bold")+ggplot2::scale_size_identity()+
    .course_scale(ggplot2::scale_colour_identity(),"cloud")+
    ggplot2::coord_cartesian(xlim=c(-1,1)*z$span[1],ylim=range(z$y)+c(-.75,.75))+
    ggplot2::labs(caption="Word size increases with count. Use the table for exact values.")+
    .fig()+.blank_map()
}
.make_positions <- function(d,target="\u4e4b",relative=TRUE) {
  .word(target)
  .flag(relative)
  a <- .ordered(d)
  docs <- document_rates(a,target)
  i <- .id(a$doc_id)
  a$position <- seq_len(nrow(a))-c(0,cumsum(docs$N))[i]
  a$fraction <- (a$position-.5)/docs$N[i]
  a$axis <- if(relative) a$fraction else a$position
  docs$end <- if(relative) 1 else docs$N
  docs$relative <- relative
  list(hits=.clean(a[a$token==target,c(.key,"token","group","position","fraction","axis")]),
       documents=docs)
}
.draw_positions <- function(t) {
  d <- t$documents
  h <- t$hits
  lev <- rev(as.character(d$doc_id))
  d$doc_id <- factor(d$doc_id,levels=lev)
  h$doc_id <- factor(h$doc_id,levels=lev)
  p <- ggplot2::ggplot(d)+
    ggplot2::geom_segment(ggplot2::aes(x=0,xend=end,y=doc_id,yend=doc_id),
                          colour="#C4D4E1",linewidth=1.5)+
    ggplot2::geom_point(data=h,ggplot2::aes(axis,doc_id),shape="|",size=8,colour=.blue)+
    ggplot2::labs(x=if(d$relative[1]) "Relative token position" else "Token index",y="Document",
                  title=paste("Target",d$target[1]),caption="Documents with no hits remain visible.")+.fig()
  if (d$relative[1]) p <- p+ggplot2::scale_x_continuous(labels=.percent)
  p
}
.make_concordance <- function(d,target="\u4e4b",window=3L,limit=12L) {
  .num(limit,1,40)
  z <- kwic_table(d,target,window)
  if (!nrow(z)) stop("No concordance matches")
  list(matches=z,shown=utils::head(z,limit))
}
.draw_concordance <- function(t) {
  z <- t$shown
  z$row <- rev(seq_len(nrow(z)))
  span <- max(1,nchar(c(z$left,z$right),type="width"))
  sep <- (max(nchar(z$keyword,type="width"))/2+1)
  size <- min(4,98/(2*(span+sep)+4),64/nrow(z))
  ggplot2::ggplot(z,ggplot2::aes(y=row))+
    ggplot2::geom_text(ggplot2::aes(label=left),x=-sep,hjust=1,size=size,colour=.dark)+
    ggplot2::geom_text(ggplot2::aes(label=keyword),x=0,fontface="bold",size=size,colour=.orange)+
    ggplot2::geom_text(ggplot2::aes(label=right),x=sep,hjust=0,size=size,colour=.dark)+
    ggplot2::coord_cartesian(xlim=c(-1,1)*(span+sep+2),ylim=c(.3,nrow(z)+.7))+
    ggplot2::labs(caption=sprintf("Showing %d of %d hits, in document order.",nrow(z),nrow(t$matches)))+
    .fig()+.blank_map()
}
.make_register <- function(d,target="\u4e4b",scale=10000,level=.95) {
  a <- document_rates(d,target,scale)
  s <- .by(a,"group",function(x).unit_ci(x$rate,level))
  list(documents=a,intervals=s)
}
.draw_register <- function(t) {
  d <- t$documents
  s <- t$intervals
  ggplot2::ggplot(d,ggplot2::aes(group,rate))+
    ggplot2::geom_boxplot(outlier.shape=NA,width=.35,colour="#59758A",fill="#E6F1F7")+
    ggplot2::geom_point(position=ggplot2::position_jitter(width=.1,height=0,seed=1),
                        size=2,colour=.blue,alpha=.85)+
    ggplot2::geom_pointrange(data=s,ggplot2::aes(x=group,y=estimate,ymin=lower,ymax=upper),
       inherit.aes=FALSE,colour=.orange,na.rm=TRUE,position=ggplot2::position_nudge(x=.26))+
    ggplot2::labs(y=paste("Rate per",d$scale[1],"tokens"),x="Corpus group",
      title=paste("Target",d$target[1]),
      caption=paste0("One point per document. Orange: mean and ",.percent(s$level[1]),
                     " t interval for n >= 2."))+.fig()
}
.make_trend <- function(d,step=1L,scale=10000,level=.95,reps=1000L,seed=42L) {
  .checklevel(level)
  .num(step,1)
  .num(scale,1,1e9,FALSE)
  .num(reps,100,20000)
  .unique_key(d,"doc_id")
  a <- .nums(d,c("total","hits"),0,Inf,TRUE)
  a <- .nums(a,"period",-Inf,Inf,TRUE)
  if (any(a$total==0 | a$hits>a$total)) stop("Require hits <= total and positive total")
  if (any((a$period-min(a$period))%%step!=0)) stop("Periods must align with the selected step")
  if (nrow(a)*reps>5e7) stop("Use fewer resamples for this dataset")
  a <- a[order(a$period,a$doc_id,method="radix"),]
  a$rate <- a$hits/a$total*scale
  s <- .rand(seed,.by(a,"period",function(q){
    n <- nrow(q)
    ci <- if(n<2) c(NA_real_,NA_real_) else {
      bs <- replicate(reps,mean(q$rate[sample.int(n,n,replace=TRUE)]))
      stats::quantile(bs,c((1-level)/2,(1+level)/2),names=FALSE)
    }
    data.frame(n=n,estimated=mean(q$rate),lower=ci[1],upper=ci[2],tokens=sum(q$total),
               level=level,scale=scale,reps=reps,seed=seed)
  }))
  s$segment <- cumsum(c(TRUE,diff(s$period)!=step))
  s$band <- cumsum(c(TRUE,diff(s$period)!=step | utils::head(s$n,-1)<2 | utils::tail(s$n,-1)<2))
  list(periods=s,documents=.clean(a))
}
.draw_trend <- function(t) {
  s <- t$periods
  d <- t$documents
  ok <- s$n>1 & (duplicated(s$band)|duplicated(s$band,fromLast=TRUE))
  seg <- duplicated(s$segment)|duplicated(s$segment,fromLast=TRUE)
  p <- ggplot2::ggplot(s,ggplot2::aes(period,estimated))+
    ggplot2::geom_ribbon(data=s[ok,],ggplot2::aes(ymin=lower,ymax=upper,group=band),
                         fill="#CBE4F1",alpha=.75)+
    ggplot2::geom_point(data=d,ggplot2::aes(period,rate),colour="#8D9CA8",size=1.2)+
    ggplot2::geom_line(data=s[seg,],ggplot2::aes(group=segment),linewidth=.8,colour=.blue)+
    ggplot2::geom_linerange(ggplot2::aes(ymin=lower,ymax=upper),colour=.blue,na.rm=TRUE)+
    ggplot2::geom_point(colour=.blue,size=2.2)+
    ggplot2::labs(x="Period",y=paste("Document rate per",s$scale[1],"tokens"),
       caption=paste0("Pointwise ",.percent(s$level[1])," document bootstrap intervals. Gaps are not interpolated."))+.fig()
  if (nrow(s)<=14) p <- p+ggplot2::scale_x_continuous(breaks=s$period,
      labels=paste0(s$period,"\nn=",s$n))
  p
}
