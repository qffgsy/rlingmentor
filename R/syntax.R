# One integer token per row and one rooted basic tree per sentence.
.syntax <- function(d) {
  .unique_key(d,c("doc_id","sent_id","token_id"))
  require_cols(d,c("token","relation"))
  x <- .nums(d,c("token_id","head_id"),0,Inf,TRUE)
  .unique_key(x,c("doc_id","sent_id","token_id"))
  x$id <- .pair_id(x$doc_id,x$sent_id)
  x <- x[order(x$id,x$token_id),]
  for (j in split(seq_len(nrow(x)),x$id)) {
    a <- x$token_id[j]
    h <- x$head_id[j]
    if(any(a!=seq_along(a)) || any(h>length(a)) || any(a==h) || sum(h==0)!=1L)
      stop("Each sentence needs consecutive IDs from 1, legal heads and one root")
    if(any((h==0)!=(tolower(x$relation[j])=="root")))
      stop("Use relation root exactly for head_id 0")
    # Linear-time traversal with a three-state visitation vector.
    state <- integer(length(a))
    for (node in a) if(state[node]==0L) {
      k <- node
      while (k>0 && state[k]==0L) {state[k] <- 1L; k <- h[k]}
      if (k>0 && state[k]==1L) stop("Cycle in dependency tree")
      k <- node
      while (k>0 && state[k]==1L) {state[k] <- 2L; k <- h[k]}
    }
  }
  x$direction <- ifelse(x$head_id==0,"Root",ifelse(x$token_id<x$head_id,"Left","Right"))
  x$distance <- ifelse(x$head_id==0,NA_real_,abs(x$token_id-x$head_id))
  x$head_token <- ifelse(x$head_id==0,"ROOT",x$token[seq_len(nrow(x))-x$token_id+x$head_id+
                                                as.integer(x$head_id==0)])
  .clean(x)
}
.make_tree <- function(d,sentence=1L) {
  x <- .syntax(d)
  .num(sentence,1,max(x$id))
  a <- x[x$id==sentence,]
  if(nrow(a)>55) stop("Use the distribution view for sentences over 55 words")
  list(sentence=.clean(a),sentences=unique(x[c("id","doc_id","sent_id")]))
}
.draw_tree <- function(t) {
  z <- t$sentence
  edge <- z[z$direction!="Root",]
  r <- z$token_id[z$direction=="Root"]
  p <- ggplot2::ggplot()
  ymax <- max(c(edge$distance,1))+.78
  size <- min(4,74/nrow(z))
  if(nrow(edge)) {
    path <- do.call(rbind,lapply(seq_len(nrow(edge)),function(i) {
      a <- edge[i,]
      s <- seq(0,1,length.out=80)
      gap <- sign(a$token_id-a$head_id)*.13
      data.frame(key=i,x=(a$head_id+gap)*(1-s)+(a$token_id-gap)*s,
                 y=.16+a$distance*4*s*(1-s),direction=a$direction)
    }))
    p <- p+ggplot2::geom_path(data=path,ggplot2::aes(x,y,group=key,colour=direction),
       linewidth=.58,arrow=grid::arrow(length=grid::unit(1.65,"mm"),type="closed"))+
       ggplot2::geom_label(data=edge,ggplot2::aes((head_id+token_id)/2,distance+.16,
             label=relation,colour=direction),size=size*.78,label.padding=grid::unit(.1,"lines"))+
       .course_scale(ggplot2::scale_colour_manual(values=c(Left=.blue,Right=.orange),guide="none"),"left")
  }
  p+ggplot2::annotate("segment",x=r,xend=r,y=ymax-.13,yend=.16,colour=.dark,
      arrow=grid::arrow(length=grid::unit(1.7,"mm"),type="closed"))+
    ggplot2::annotate("text",x=r,y=ymax+.08,label="ROOT",colour=.dark,size=3.2)+
    ggplot2::geom_text(data=z,ggplot2::aes(token_id,0,label=token),vjust=1,
                        fontface="bold",colour=.dark,size=size)+
    ggplot2::coord_cartesian(xlim=c(.45,nrow(z)+.55),ylim=c(-.13*ymax,1.1*ymax))+
    ggplot2::labs(caption=paste(z$doc_id[1],z$sent_id[1]," | Arrows run from head to dependent."))+
    .fig()+.blank_map()
}
.make_dependency <- function(d,view="relation") {
  .pick(view,c("relation","length","direction"))
  z <- .syntax(d)
  a <- z[z$direction!="Root",]
  if (!nrow(a)) stop("No non-root dependency edges")
  s <- .by(a,c("relation","direction"),function(x)data.frame(n=nrow(x),
         mean_length=mean(x$distance)))
  l <- .by(a,c("distance","direction"),function(x)data.frame(n=nrow(x)))
  dir <- .by(a,"direction",function(x)data.frame(n=nrow(x)))
  list(relations=s,lengths=l,directions=dir,arcs=a,
       settings=data.frame(view=view,roots=sum(z$direction=="Root")))
}
.draw_dependency <- function(t) {
  v <- t$settings$view
  p <- switch(v,relation=ggplot2::ggplot(t$relations,ggplot2::aes(n,relation,fill=direction))+
       ggplot2::geom_col(width=.65)+ggplot2::labs(x="Dependencies",y="Relation"),
      length=ggplot2::ggplot(t$lengths,ggplot2::aes(distance,n,fill=direction))+
       ggplot2::geom_col(width=.78)+ggplot2::labs(x="Head-dependent distance (tokens)",y="Dependencies"),
      direction=ggplot2::ggplot(t$directions,ggplot2::aes(direction,n,fill=direction))+
       ggplot2::geom_col(width=.6)+ggplot2::labs(x="Dependent is on the ...",y="Dependencies"))
  p+.course_scale(ggplot2::scale_fill_manual(values=c(Left=.blue,Right=.orange)),"left")+
    ggplot2::labs(fill="Dependent",caption=sprintf("Left/right relative to head. Excluded %d roots.",
                  t$settings$roots))+.fig()
}
