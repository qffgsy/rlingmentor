# Undirected graph: a pair of token positions contributes exactly once.
.make_network <- function(d,target="\u4e4b",window=2L,min_n=1L,limit=12L,seed=42L) {
  .num(window,1,100)
  .num(min_n)
  .num(limit,2,35)
  .num(seed,0,.Machine$integer.max)
  a <- .ordered(d)
  # Optional ego network includes ties between the selected neighbours.
  terms <- if (is.null(target)) {
    utils::head(frequency_rank(a,by_group=FALSE)$token,limit)
  } else {
    .word(target)
    x <- collocations(a,target,window,min_n=min_n,sort_by="n")
    c(target,utils::head(x$token[x$token!=target],limit-1L))
  }
  k <- length(terms)
  if (k<2) stop("No network edges at this threshold")
  id <- match(a$token,terms)
  sid <- .pair_id(a$doc_id,a$sent_id)
  counts <- numeric(k*k)
  for (h in seq_len(min(window,nrow(a)-1))) {
    i <- seq_len(nrow(a)-h)
    i <- i[sid[i]==sid[i+h] & !is.na(id[i]) & !is.na(id[i+h])]
    u <- pmin(id[i],id[i+h])
    v <- pmax(id[i],id[i+h])
    counts <- counts+tabulate((v+(u-1L)*k)[u!=v],k*k)
  }
  e <- which(counts>=min_n)
  if(!length(e)) stop("No network edges at this threshold")
  i <- (e-1L)%/%k+1L
  j <- (e-1L)%%k+1L
  pos <- .rand(seed,sample.int(k-as.integer(!is.null(target))))
  theta <- (pos-1)*2*pi/length(pos)
  center <- if(is.null(target)) numeric() else 0
  nodes <- data.frame(token=terms,n=tabulate(id,k),degree=tabulate(c(i,j),k),
                      x=c(center,cos(theta)),y=c(center,sin(theta)))
  nodes$role <- ifelse(nodes$x==0 & nodes$y==0,"Target","Term")
  edges <- data.frame(from=terms[i],to=terms[j],weight=counts[e],
    x=nodes$x[i],y=nodes$y[i],xend=nodes$x[j],yend=nodes$y[j])
  list(edges=edges[order(-edges$weight),],nodes=nodes,
       settings=data.frame(window=window,min_n=min_n,seed=seed,limit=limit))
}
.draw_network <- function(t) {
  s <- t$settings
  v <- t$nodes
  ggplot2::ggplot()+
    ggplot2::geom_segment(data=t$edges,ggplot2::aes(x,y,xend=xend,yend=yend,linewidth=weight),
                          colour="#5985A4",alpha=.62)+
    ggplot2::scale_linewidth_continuous(range=c(.35,2.7),breaks=function(x) unique(round(pretty(x,4))))+
    ggplot2::geom_label(data=v,ggplot2::aes(x,y,label=token,fill=role),colour="white",
      size=if(nrow(v)>20) 2.6 else 3.5,show.legend=FALSE)+
    ggplot2::scale_fill_manual(values=c(Target=.orange,Term=.blue))+
    ggplot2::coord_equal(xlim=c(-1.24,1.24),ylim=c(-1.08,1.08))+
    ggplot2::labs(linewidth="Co-occurrences",
       caption=sprintf("Same sentence, distance <= %d. Minimum %d pairs. Layout seed %d.",
                       s$window,s$min_n,s$seed))+.fig()+.blank_map()
}
.make_colloc_dot <- function(d,target="\u4e4b",window=2L,min_n=1L,limit=15L) {
  .num(limit,1,60)
  a <- collocations(d,target,window,min_n=min_n,sort_by="n")
  if (!nrow(a)) stop("No collocations")
  z <- utils::head(a,limit)
  list(neighbours=a,shown=rbind(data.frame(term=z$token,side="Left",count=-z$left),
                                data.frame(term=z$token,side="Right",count=z$right)),
       settings=data.frame(target=target,window=window))
}
.draw_colloc_dot <- function(t) {
  z <- t$shown
  z$term <- factor(z$term,rev(unique(z$term)))
  g <- max(abs(z$count))
  ggplot2::ggplot(z,ggplot2::aes(count,term,colour=side,shape=side))+
    ggplot2::geom_vline(xintercept=0,colour="#99ABBB")+
    ggplot2::geom_segment(ggplot2::aes(xend=0,yend=term),linewidth=.8)+
    ggplot2::geom_point(size=2.5)+.course_scale(ggplot2::scale_colour_manual(values=c(Left=.blue,Right=.orange)),"left")+
    ggplot2::scale_x_continuous(limits=c(-g,g),labels=abs,breaks=if(g<6) -g:g else ggplot2::waiver())+
    ggplot2::labs(x="Left                     Count                     Right",y=NULL,colour=NULL,
                  shape=NULL,title=paste("Target",t$settings$target," | Window",t$settings$window))+.fig()
}
.make_pos_dot <- function(d) list(result=pos_distribution(d))
.draw_pos_dot <- function(t) {
  z <- t$result
  ggplot2::ggplot(z,ggplot2::aes(pos,proportion,colour=group,shape=group))+
    ggplot2::geom_point(size=2.6,position=ggplot2::position_dodge(width=.5))+
    ggplot2::scale_y_continuous(labels=.percent,limits=c(0,1))+ggplot2::coord_flip()+
    .course_scale(ggplot2::scale_colour_manual(values=.palette(z$group)),"nominal")+
    ggplot2::scale_shape_manual(values=rep(c(16,17,15,3,7,8),length.out=length(unique(z$group))))+
    ggplot2::labs(y="Share of tokens in group",x="POS",shape="Group",colour="Group")+.fig()
}
.make_matrix <- function(d,fill_by="proportion",style="classic") {
  .classic(style)
  .pick(fill_by,c("proportion","n"))
  list(result=transition_table(d),settings=data.frame(fill_by=fill_by,style=style))
}
.draw_matrix <- function(t) plot_transition(t$result,t$settings$style,t$settings$fill_by)
.make_flow <- function(d,min_confidence=NULL) {
  check_tokens(d)
  require_cols(d,c("pos_base","pos_context"))
  a <- d
  if (!is.null(min_confidence)) {
    .num(min_confidence,0,1,FALSE)
    .cols(d,"confidence")
    if (!is.numeric(d$confidence) || any(!is.na(d$confidence) &
        (!is.finite(d$confidence)|d$confidence<0|d$confidence>1))) stop("confidence must be in [0,1]")
    a <- d[!is.na(d$confidence) & d$confidence>=min_confidence,]
  }
  if (!nrow(a)) stop("No retained annotations")
  if (length(unique(a$pos_base))*length(unique(a$pos_context))>1200)
    stop("Aggregate the category inventory before drawing")
  z <- transition_table(a)
  z <- z[z$n>0,]
  z <- z[order(z$base,z$context,method="radix"),]
  z$a1 <- cumsum(z$n)
  z$a0 <- z$a1-z$n
  order_b <- order(z$context,z$base,method="radix")
  z$b1[order_b] <- cumsum(z$n[order_b])
  z$b0 <- z$b1-z$n
  list(flows=.clean(z),audit=data.frame(total=nrow(d),retained=nrow(a),excluded=nrow(d)-nrow(a)))
}
.draw_flow <- function(t) {
  z <- t$flows
  x <- seq(0,1,length.out=54)
  w <- x*x*(3-2*x)
  r <- do.call(rbind,lapply(seq_len(nrow(z)),function(i) {
    a <- z[i,]
    data.frame(id=i,base=a$base,x=c(x,rev(x)),
               y=c((1-w)*a$a0+w*a$b0,rev((1-w)*a$a1+w*a$b1)))
  }))
  lhs <- .by(z,"base",function(a)data.frame(y0=min(a$a0),y1=max(a$a1)))
  rhs <- .by(z,"context",function(a)data.frame(y0=min(a$b0),y1=max(a$b1)))
  ggplot2::ggplot()+
    ggplot2::geom_polygon(data=r,ggplot2::aes(x,y,group=id,fill=base),alpha=.64,colour="white",linewidth=.22)+
    ggplot2::geom_rect(data=lhs,ggplot2::aes(xmin=-.03,xmax=0,ymin=y0,ymax=y1,fill=base))+
    ggplot2::geom_rect(data=rhs,ggplot2::aes(xmin=1,xmax=1.03,ymin=y0,ymax=y1),fill=.dark,colour="white")+
    ggplot2::geom_text(data=lhs,ggplot2::aes(y=(y0+y1)/2,label=paste(base,y1-y0)),x=-.05,hjust=1,size=3.4)+
    ggplot2::geom_text(data=rhs,ggplot2::aes(y=(y0+y1)/2,label=paste(context,y1-y0)),x=1.05,hjust=0,size=3.4)+
    .course_scale(ggplot2::scale_fill_manual(values=.palette(z$base),guide="none"),"nominal")+
    ggplot2::coord_cartesian(xlim=c(-.42,1.42))+
    ggplot2::labs(title="Base class   to   contextual class",
       caption=sprintf("Ribbon width = token count. Included %d of %d annotations.",
                       t$audit$retained,t$audit$total))+.fig()+.blank_map()
}
# Signed effects always use a common symmetric scale on both sides of zero.
plot_keyword_effects <- function(x,limit=15L) {
  .num(limit,1,100)
  .cols(x,c("token","target","reference"))
  metric <- if ("log_ratio" %in% names(x)) "log_ratio" else "delta"
  a <- .nums(x,metric)
  m <- a[[metric]]
  i <- utils::head(order(-abs(m),method="radix"),limit)
  z <- data.frame(term=a$token[i],effect=m[i])
  z$term <- factor(z$term,z$term[order(z$effect)])
  z$side <- ifelse(z$effect<0,.orange,.blue)
  b <- max(abs(z$effect))
  if (!b) b <- 1
  ggplot2::ggplot(z,ggplot2::aes(effect,term,fill=side))+
    ggplot2::geom_col(width=.68)+.course_scale(ggplot2::scale_fill_identity(),"effect")+
    ggplot2::geom_vline(xintercept=0,colour=.dark,linewidth=.3)+
    ggplot2::scale_x_continuous(limits=c(-b,b))+
    ggplot2::labs(x=if(metric=="log_ratio") "Smoothed log2 ratio" else "Difference in document means",
       title=paste("Negative:",.one(a$reference,"reference")," | Positive:",.one(a$target,"target")),y=NULL,
       caption="Bar length represents effect size. Adjusted p-values are in the results table.")+.fig()
}
