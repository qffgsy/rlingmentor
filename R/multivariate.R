# Construct a bounded document-feature count table from token or POS labels.
document_features <- function(d,field="pos",limit=100L) {
  check_tokens(d)
  .word(field)
  require_cols(d,field)
  .num(limit,2,2000)
  ids <- as.character(d$doc_id)
  x <- as.character(d[[field]])
  lex <- sort(unique(x),method="radix")
  n <- tabulate(match(x,lex))
  lex <- utils::head(lex[order(-n,lex,method="radix")],limit)
  if(length(unique(ids))*length(lex)>3e6) stop("Too many cells. Reduce limit.")
  z <- table(factor(ids,levels=unique(ids)),factor(x,levels=lex))
  a <- as.data.frame.matrix(z)
  names(a) <- paste0("f_",lex)
  out <- data.frame(doc_id=unique(ids),group=as.character(d$group[!duplicated(ids)]),a,check.names=FALSE)
  .clean(out)
}
.features <- function(d,relative=TRUE,standardize=TRUE,counts=FALSE,min_docs=3L) {
  .flag(relative)
  .flag(standardize)
  .unique_key(d,"doc_id")
  if ("group" %in% names(d)) require_cols(d,"group") else d$group <- "All"
  cols <- setdiff(names(d),c("doc_id","group"))
  if (length(cols)<2 || nrow(d)<min_docs) stop("Need more documents or features")
  if (length(cols)*nrow(d)>2e6 || min(nrow(d),length(cols))>1500)
    stop("Reduce the feature matrix for an interactive analysis")
  x <- as.matrix(.nums(d,cols,0,Inf,counts)[cols])
  if (any(rowSums(x)<=0)) stop("No all-zero documents allowed")
  rownames(x) <- as.character(d$doc_id)
  raw <- x
  if (relative) x <- x/rowSums(x)
  keep <- if(counts) colSums(x)>0 else apply(x,2L,stats::sd)>1e-12
  if (sum(keep)<2L) stop("Need at least two non-degenerate features")
  audit <- data.frame(feature=cols,retained=keep,total=colSums(raw),row.names=NULL)
  x <- x[,keep,drop=FALSE]
  if(standardize) x <- scale(x)
  list(x=x,docs=.clean(d[c("doc_id","group")]),audit=audit,
       preprocess=data.frame(relative=relative,standardize=standardize))
}
.make_pca <- function(d,relative=TRUE,standardize=TRUE,view="scores",labels=TRUE) {
  .pick(view,c("scores","loadings","scree"))
  .flag(labels)
  a <- .features(d,relative,standardize)
  m <- stats::prcomp(a$x,center=TRUE,scale.=FALSE)
  if (m$sdev[2]<1e-10*m$sdev[1]) stop("Need at least two independent components")
  v <- m$sdev^2/sum(m$sdev^2)
  list(scores=cbind(a$docs,as.data.frame(m$x,row.names=NULL)),
       loadings=data.frame(feature=rownames(m$rotation),m$rotation,row.names=NULL),
       variance=data.frame(axis=seq_along(v),share=v,cumulative=cumsum(v)),
       features=a$audit,settings=cbind(a$preprocess,view=view,labels=labels))
}
.scree <- function(z,xlab) ggplot2::ggplot(z,ggplot2::aes(axis,share))+
  ggplot2::geom_col(fill=.blue,width=.64)+ggplot2::geom_line(ggplot2::aes(y=cumulative),colour=.orange)+
  ggplot2::geom_point(ggplot2::aes(y=cumulative),colour=.orange)+
  ggplot2::scale_y_continuous(labels=.percent,limits=c(0,1.0000001))+
  ggplot2::labs(x=xlab,y="Share explained",caption="Orange line: cumulative share.")+.fig()
.norm_note <- function(s) paste(if(s$relative)"Row proportions." else "Raw features.",
                                if(s$standardize)"Column z-scores." else "No variance scaling.")
.axes_zero <- function() list(ggplot2::geom_hline(yintercept=0,linewidth=.3,colour="#B4C0C8"),
  ggplot2::geom_vline(xintercept=0,linewidth=.3,colour="#B4C0C8"),
  ggplot2::coord_equal(),ggplot2::scale_x_continuous(expand=ggplot2::expansion(mult=.17)),
  ggplot2::scale_y_continuous(expand=ggplot2::expansion(mult=.19)))
.draw_pca <- function(t) {
  v <- t$variance$share
  s <- t$settings
  if(s$view=="scree") return(.scree(t$variance,"Principal component"))
  if(s$view=="scores") {
    a <- t$scores
    p <- ggplot2::ggplot(a,ggplot2::aes(PC1,PC2,colour=group))+
      .axes_zero()+ggplot2::geom_point(ggplot2::aes(shape=group),size=2.8)+
      .course_scale(ggplot2::scale_colour_manual(values=.palette(a$group)),"nominal")+
      ggplot2::scale_shape_manual(values=rep(c(16,17,15,3,7),length.out=length(unique(a$group))))+
      ggplot2::labs(colour="Group",shape="Group")
    if(s$labels) p <- p+.labels(ggplot2::aes(label=doc_id))
  } else {
    p <- ggplot2::ggplot(t$loadings,ggplot2::aes(PC1,PC2))+
      .axes_zero()+ggplot2::geom_segment(ggplot2::aes(xend=PC1,yend=PC2),x=0,y=0,
        arrow=grid::arrow(length=grid::unit(1.8,"mm")),colour=.blue)+
      ggplot2::geom_text(ggplot2::aes(label=feature),size=3.3,vjust=-.55,check_overlap=TRUE)
  }
  p+ggplot2::labs(x=paste("PC1",.percent(v[1])),y=paste("PC2",.percent(v[2])),
                  caption=.norm_note(s))+.fig()
}
.make_ca <- function(d,view="both",labels=TRUE) {
  .pick(view,c("both","documents","features","scree"))
  .flag(labels)
  a <- .features(d,FALSE,FALSE,TRUE)
  p <- a$x/sum(a$x)
  r <- rowSums(p)
  colmass <- colSums(p)
  exp <- outer(r,colmass)
  sv <- svd((p-exp)/sqrt(exp))
  if (length(sv$d)<2L || sv$d[2]<max(1e-12,sv$d[1]*1e-10)) stop("Need two nonzero CA axes")
  keep <- sv$d>max(1e-12,sv$d[1]*1e-10)
  pc <- function(m,w) {
    z <- sweep(m[,keep,drop=FALSE],2L,sv$d[keep],"*")/sqrt(w)
    colnames(z) <- paste0("CA",seq_len(ncol(z)))
    as.data.frame(z)
  }
  inertia <- sv$d[keep]^2
  s <- inertia/sum(inertia)
  list(scores=cbind(a$docs,pc(sv$u,r)),
       coordinates=data.frame(feature=colnames(p),pc(sv$v,colmass),row.names=NULL),
       inertia=data.frame(axis=seq_along(s),inertia=inertia,share=s,cumulative=cumsum(s)),
       features=a$audit,settings=data.frame(view=view,labels=labels))
}
.draw_ca <- function(t) {
  v <- t$inertia$share
  what <- t$settings$view
  if(what=="scree") return(.scree(t$inertia,"Correspondence axis"))
  z <- rbind(data.frame(name=t$scores$doc_id,type="Document",t$scores[c("CA1","CA2")]),
             data.frame(name=t$coordinates$feature,type="Feature",t$coordinates[c("CA1","CA2")]))
  if (what!="both") z <- z[z$type==if(what=="documents") "Document" else "Feature",]
  p <- ggplot2::ggplot(z,ggplot2::aes(CA1,CA2,colour=type))+
    .axes_zero()+ggplot2::geom_point(ggplot2::aes(shape=type),size=2.5)+
    .course_scale(ggplot2::scale_colour_manual(values=c(Document=.blue,Feature=.orange)),"ca")+
    ggplot2::labs(x=paste("CA1",.percent(v[1])),y=paste("CA2",.percent(v[2])),
           colour=NULL,shape=NULL,caption="Principal coordinates. Do not interpret document-to-feature distances.")+.fig()
  if(t$settings$labels) p <- p+.labels(ggplot2::aes(label=name))
  p
}
.make_cluster <- function(d,k=3L,method="ward.D2",relative=TRUE,standardize=TRUE,view="tree") {
  .pick(method,c("ward.D2","complete","average","single"))
  .pick(view,c("tree","heatmap"))
  if(nrow(d)>1500L) stop("This interactive dendrogram is limited to 1500 rows")
  .num(k,2,nrow(d))
  a <- .features(d,relative,standardize,min_docs=2L)
  m <- stats::hclust(stats::dist(a$x,method="euclidean"),method=method)
  ids <- stats::cutree(m,k=k)
  z <- a$docs[m$order,,drop=FALSE]
  z$cluster <- unname(ids[m$order])
  z$order <- seq_len(nrow(z))
  n <- nrow(z)
  x <- c(match(seq_len(n),m$order),numeric(n-1))
  y <- c(rep(0,n),m$height)
  seg <- vector("list",n-1)
  for (i in seq_len(n-1L)) {
    child <- m$merge[i,]
    id <- ifelse(child<0,-child,n+child)
    xx <- x[id]
    x[n+i] <- mean(xx)
    seg[[i]] <- data.frame(x=c(xx,xx[1]),xend=c(xx,xx[2]),y=c(y[id],m$height[i]),yend=m$height[i])
  }
  mat <- a$x[m$order,,drop=FALSE]
  list(membership=.clean(z),segments=do.call(rbind,seg),features=a$audit,
       matrix=data.frame(doc_id=z$doc_id,mat,check.names=FALSE,row.names=NULL),
       settings=cbind(a$preprocess,method=method,k=k,view=view))
}
.draw_cluster <- function(t) {
  d <- t$membership
  s <- t$settings
  cap <- paste("Euclidean,",s$method,"|",.norm_note(s))
  if(s$view=="heatmap") {
    x <- t$matrix[-1]
    z <- data.frame(name=rep(names(x),each=nrow(x)),doc_id=factor(d$doc_id,rev(d$doc_id)),
                    value=as.vector(as.matrix(x)))
    p <- ggplot2::ggplot(z,ggplot2::aes(name,doc_id,fill=value))+
      ggplot2::geom_tile(colour="white",linewidth=.15)+
      ggplot2::labs(x=NULL,y=NULL,caption=cap)+.fig()+
      ggplot2::theme(axis.text.x=ggplot2::element_text(angle=35,hjust=1))
    if(s$standardize) p <- p+ggplot2::scale_fill_gradient2(low=.orange,mid="#F4F4F4",high=.blue,name="z")
    else p <- p+ggplot2::scale_fill_gradient(low="#EBF0FC",high=.blue,name="Value")
    return(p)
  }
  ggplot2::ggplot(t$segments)+ggplot2::geom_segment(ggplot2::aes(x,y,xend=xend,yend=yend),
                                                      colour=.dark,linewidth=.6)+
    ggplot2::geom_point(data=d,ggplot2::aes(order,0,colour=factor(cluster)),size=2.7)+
    ggplot2::scale_x_continuous(breaks=d$order,labels=d$doc_id)+
    .course_scale(ggplot2::scale_colour_manual(values=.palette(d$cluster)),"nominal")+
    ggplot2::labs(x=NULL,y="Merge height",colour="Cluster",caption=cap)+.fig()+
    ggplot2::theme(axis.text.x=ggplot2::element_text(angle=60,hjust=1))
}
