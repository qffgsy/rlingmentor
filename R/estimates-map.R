# Extract model output using the model's coefficient names and design matrix.
# Wald intervals for GLMs, residual-t intervals for univariate linear models.
.model_ok <- function(model,level) {
  .checklevel(level)
  if (!inherits(model,"lm") || inherits(model,"mlm") || anyNA(stats::coef(model)) ||
      stats::df.residual(model)<1) stop("Use a full-rank univariate lm or glm with residual df")
  if (inherits(model,"glm") && (!isTRUE(model$converged) || isTRUE(model$boundary)))
    stop("Model has not converged or is at a boundary")
  if (inherits(model,"glm") && model$family$family %in% c("binomial","poisson"))
    stats::qnorm((1+level)/2)
  else stats::qt((1+level)/2,stats::df.residual(model))
}
model_intervals <- function(model,reference,level=.95,exponentiate=FALSE) {
  .word(reference)
  .flag(exponentiate)
  cv <- .model_ok(model,level)
  y <- stats::coef(model)
  se <- sqrt(diag(stats::vcov(model)))
  label <- if(inherits(model,"glm")) paste("Coefficient on",model$family$link,"scale") else "Coefficient"
  if (exponentiate) {
    if (!inherits(model,"glm") || !model$family$link %in% c("log","logit"))
      stop("Exponentiation requires a log or logit link")
    label <- if (model$family$link=="logit") "Odds ratio" else "Mean ratio"
  }
  cvt <- if(exponentiate) exp else identity
  z <- data.frame(term=names(y),estimate=cvt(y),lower=cvt(y-cv*se),upper=cvt(y+cv*se),
                  scale=label,level=level,reference=reference,
                  null=as.integer(exponentiate),row.names=NULL)
  if(any(!is.finite(as.matrix(z[c("estimate","lower","upper")]))))
    stop("Non-finite interval. Inspect fit and model scale.")
  z
}
prediction_intervals <- function(model,newdata,x,group=NULL,level=.95) {
  .word(x)
  cv <- .model_ok(model,level)
  if (!is.null(group)) .word(group)
  require_cols(newdata,c(x,group))
  g <- if(is.null(group)) "All" else as.character(newdata[[group]])
  glm <- inherits(model,"glm")
  pred <- stats::predict(model,newdata=newdata,se.fit=TRUE,type=if(glm)"link" else "response")
  if (length(pred$fit)!=nrow(newdata) || any(!is.finite(c(pred$fit,pred$se.fit))))
    stop("Invalid prediction grid")
  f <- if (glm) model$family$linkinv else identity
  lo <- f(pred$fit-cv*pred$se.fit)
  hi <- f(pred$fit+cv*pred$se.fit)
  data.frame(group=g,x=newdata[[x]],estimate=f(pred$fit),lower=pmin(lo,hi),upper=pmax(lo,hi),
             level=level,scale="Fitted mean (response scale)",row.names=NULL)
}
.intervals <- function(d) {
  a <- .nums(d,c("estimate","lower","upper","level"))
  require_cols(a,"scale")
  .checklevel(.one(a$level,"confidence level"))
  .one(a$scale,"measurement scale")
  if (any(a$lower>a$estimate | a$estimate>a$upper)) stop("Check lower <= estimate <= upper")
  a
}
.make_forest <- function(d,ratio=NULL) {
  x <- .intervals(d)
  .unique_key(x,"term")
  require_cols(x,"reference")
  .one(x$reference,"reference label")
  if (is.null(ratio)) ratio <- if ("null" %in% names(x))
    .one(.nums(x,"null",0,1,TRUE)$null,"null value")==1 else FALSE
  .flag(ratio)
  if (ratio && any(x$lower<=0)) stop("Ratio scale requires positive intervals")
  if ("null" %in% names(x) && any(.nums(x,"null")$null!=as.numeric(ratio)))
    stop("Chosen reference line conflicts with null column")
  x$null <- as.integer(ratio)
  list(estimates=x)
}
.draw_forest <- function(t) {
  z <- t$estimates
  z$term <- factor(z$term,levels=rev(as.character(z$term)))
  p <- ggplot2::ggplot(z,ggplot2::aes(estimate,term))+
    ggplot2::geom_vline(xintercept=z$null[1],linetype=2,colour="#66798C")+
    ggplot2::geom_segment(ggplot2::aes(x=lower,xend=upper,yend=term),colour=.blue,linewidth=.88)+
    ggplot2::geom_point(size=2.8,colour=.dark)+
    ggplot2::labs(x=z$scale[1],y=NULL,
      caption=paste0(.percent(z$level[1])," confidence intervals. Reference: ",z$reference[1]))+.fig()
  if (z$null[1]==1) p <- p+ggplot2::scale_x_log10()
  p
}
.make_predictions <- function(d,continuous=TRUE) {
  .flag(continuous)
  z <- .intervals(d)
  if (continuous) z <- .nums(z,"x")
  .unique_key(z,c("group","x"))
  z$continuous <- continuous
  list(predictions=z)
}
.draw_predictions <- function(t) {
  z <- t$predictions
  if (!z$continuous[1]) z$x <- factor(z$x,unique(z$x))
  pal <- .palette(z$group)
  p <- ggplot2::ggplot(z,ggplot2::aes(x,estimate,colour=group,group=group))+
    .course_scale(ggplot2::scale_colour_manual(values=pal),"nominal")+.course_scale(ggplot2::scale_fill_manual(values=pal),"nominal")+
    ggplot2::labs(x="Predictor",y=z$scale[1],colour="Group",fill="Group",
      caption=paste0(.percent(z$level[1])," confidence intervals for fitted means."))+.fig()
  if(z$continuous[1]) {
    use <- duplicated(z$group) | duplicated(z$group,fromLast=TRUE)
    p+ggplot2::geom_ribbon(data=z[use,],ggplot2::aes(ymin=lower,ymax=upper,fill=group),
                            colour=NA,alpha=.16)+
      ggplot2::geom_line(data=z[use,],linewidth=.85)+ggplot2::geom_point(size=2)+
      ggplot2::geom_linerange(data=z[!use,],ggplot2::aes(ymin=lower,ymax=upper))
  } else p+ggplot2::geom_pointrange(ggplot2::aes(ymin=lower,ymax=upper),
                                      position=ggplot2::position_dodge(.45))
}
.make_diagnostics <- function(d,response="score",predictor="practice",group="course",view="residuals") {
  .word(response)
  .word(predictor)
  .pick(view,c("residuals","qq","leverage"))
  if (!is.null(group)) .word(group)
  if (anyDuplicated(c(response,predictor,group))) stop("Use distinct data columns")
  z <- .nums(d,c(response,predictor))
  frame <- data.frame(y=z[[response]],x=z[[predictor]])
  if(!is.null(group)) {
    require_cols(z,group)
    frame$g <- factor(z[[group]])
    if (nlevels(frame$g)>100L || nlevels(frame$g)<2L) stop("Choose 2 to 100 groups or omit group")
    model <- stats::lm(y~x*g,data=frame)
  } else model <- stats::lm(y~x,data=frame)
  if (stats::df.residual(model)<2 || anyNA(stats::coef(model)) ||
      any(stats::hatvalues(model) >= 1-1e-10) || stats::deviance(model)<1e-14)
    stop("Diagnostics need a full-rank fit with residual variation and replicated observations")
  q <- data.frame(row=seq_len(nrow(z)),fitted=stats::fitted(model),
        residual=stats::rstandard(model),leverage=stats::hatvalues(model),
        cook=stats::cooks.distance(model))
  q$normal <- stats::qnorm(stats::ppoints(nrow(q)))[rank(q$residual,ties.method="first")]
  list(diagnostics=q,estimates=model_intervals(model,if(is.null(group))"x = 0" else
       paste(levels(frame$g)[1],"at x = 0")),settings=data.frame(view=view,
       response=response,predictor=predictor,group=if(is.null(group))"None" else group))
}
.draw_diagnostics <- function(t) {
  v <- t$settings$view
  q <- t$diagnostics
  switch(v,qq=ggplot2::ggplot(q,ggplot2::aes(normal,residual))+
           ggplot2::geom_abline(slope=1,intercept=0,linetype=2,colour=.orange)+
           ggplot2::geom_point(colour=.blue)+ggplot2::labs(x="Theoretical normal quantile"),
         residuals=ggplot2::ggplot(q,ggplot2::aes(fitted,residual))+
           ggplot2::geom_hline(yintercept=0,linetype=2,colour=.orange)+
           ggplot2::geom_point(colour=.blue)+ggplot2::labs(x="Fitted value"),
         leverage=ggplot2::ggplot(q,ggplot2::aes(leverage,residual))+
           ggplot2::geom_point(ggplot2::aes(size=cook),colour=.blue,alpha=.8)+
           ggplot2::labs(x="Leverage",size="Cook's distance"))+
    ggplot2::labs(y="Standardised residual",
       caption=paste("OLS response:",t$settings$response," | Predictor:",t$settings$predictor,
                     " | Interaction group:",t$settings$group))+.fig()
}
# Only pre-aggregated region centres are accepted. No lookup of addresses.
.make_map <- function(d,min_speakers=5L,labels=TRUE) {
  .num(min_speakers,5,1e8)
  .flag(labels)
  .unique_key(d,"region")
  if(any(tolower(names(d)) %in% c("participant_id","speaker_id","address","name","phone","email")))
    stop("Supply aggregate region centres only, without personal identifiers")
  z <- .nums(d,c("speakers","hits","total"),0,Inf,TRUE)
  z <- .nums(.nums(z,"lon",-180,180),"lat",-90,90)
  if(any(z$total<1|z$hits>z$total|z$speakers>z$total)) stop("Invalid regional totals")
  k <- z$speakers>=min_speakers
  if (!any(k)) stop("All regions fall below the speaker threshold")
  a <- z[k,c("region","lon","lat","speakers","hits","total"),drop=FALSE]
  if (diff(range(a$lon))>180) stop("Re-centre data crossing the antimeridian before plotting")
  a$rate <- a$hits/a$total
  list(regions=.clean(a),audit=data.frame(sites=nrow(z),shown=sum(k),suppressed=sum(!k),
       threshold=min_speakers,labels=labels))
}
.draw_map <- function(t,basemap=NULL,source=NULL) {
  z <- t$regions
  if (!is.null(basemap)) {
    .word(source)
    if (!requireNamespace("sf",quietly=TRUE) || !inherits(basemap,"sf") ||
        is.na(sf::st_crs(basemap))) stop("Use an sf basemap with a declared CRS")
    b <- sf::st_transform(basemap,"OGC:CRS84")
    p <- ggplot2::ggplot()+ggplot2::geom_sf(data=b,fill="#F3F3EA",colour="#A6B4BD",linewidth=.3)+
      ggplot2::coord_sf(crs=sf::st_crs("OGC:CRS84"),default_crs=sf::st_crs("OGC:CRS84"))
  } else {
    source <- "No basemap"
    ratio <- 1/max(.15,cos(mean(range(z$lat))*pi/180))
    p <- ggplot2::ggplot()+ggplot2::coord_fixed(ratio=ratio)+
         ggplot2::scale_x_continuous(expand=ggplot2::expansion(mult=.16,add=.04))+
         ggplot2::scale_y_continuous(expand=ggplot2::expansion(mult=.21,add=.04))
  }
  p <- p+ggplot2::geom_point(data=z,ggplot2::aes(lon,lat,fill=rate,size=speakers),
         colour=.dark,shape=21,stroke=.55)+
    ggplot2::scale_fill_viridis_c(limits=c(0,1),labels=.percent,end=.94)+
    ggplot2::scale_size_area(max_size=9)+
    ggplot2::labs(x="Longitude",y="Latitude",fill="Share",size="Speakers",
      caption=sprintf("WGS84 | %s | Regional centres only. Hidden: %d sites below n = %d.",
                      source,t$audit$suppressed,t$audit$threshold))+
    .fig()+ggplot2::theme(panel.grid.major=ggplot2::element_line(colour="#DFE7EC",linewidth=.3))
  if(t$audit$labels) p <- p+ggplot2::geom_text(data=z,ggplot2::aes(lon,lat,label=region),
     size=3.1,vjust=-1.7,check_overlap=TRUE,colour=.dark)
  p
}
