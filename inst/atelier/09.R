# 09  名词在句中去了哪里？  /  双侧桑基图
# 用 run_task 取得流量表，在 a0 与 a1 和 b0 与 b1 之间做三次平滑插值。分支文字与左端对齐。
# 教学标注只演示常类与语境的关系。类别变化本身不能证明使动或意动。
draw <- function(d, theme="song", purpose="scientific", styled=TRUE, min_confidence=NULL) {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  g <- run_task("flow",d,min_confidence=min_confidence)$tables
  a <- g$flows
  if (!styled) return(ggplot(a,aes(base,n,fill=context))+geom_col()+labs(x="词典常类",y="词次"))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  label <- c(NOUN="名词",VERB="动词",PRON="代词",ADV="副词",ADJ="形容词")
  x <- seq(0,1,length.out=90)
  h <- x^2*(3-2*x)
  r <- do.call(rbind,lapply(seq_len(nrow(a)),function(i) {
    v <- a[i,]
    lo <- (1-h)*v$a0+h*v$b0
    hi <- (1-h)*v$a1+h*v$b1
    data.frame(x=c(x,rev(x)),y=c(lo,rev(hi)),id=i,change=v$base!=v$context)
  }))
  side <- function(key,lo,hi,pos) do.call(rbind,lapply(unique(key),function(k) {
    left <- min(lo[key==k]); right <- max(hi[key==k])
    stopifnot(right-left==sum(a$n[key==k]))
    data.frame(x=pos,y=(left+right)/2,start=left,end=right,txt=paste(label[k],right-left))
  }))
  lhs <- side(a$base,a$a0,a$a1,0)
  rhs <- side(a$context,a$b0,a$b1,1)
  a$stamp <- paste0("转作",label[a$context],"  ",a$n)
  v <- a[a$base!=a$context,]
  m <- sum(a$n)
  stopifnot(m==g$audit$retained,sum(lhs$end-lhs$start)==m,sum(rhs$end-rhs$start)==m)
  ggplot()+
    geom_polygon(data=r,aes(x,y,group=id,fill=change),alpha=.75,colour=bg,linewidth=.38)+
    geom_segment(data=rbind(lhs,rhs),aes(x,start,xend=x,yend=end),colour=ink,linewidth=1.4)+
    geom_text(data=lhs,aes(-.035,y,label=txt),hjust=1,size=4.1,colour=ink,family=s$plot.title$family)+
    geom_text(data=rhs,aes(1.035,y,label=txt),hjust=0,size=4.1,colour=ink,family=s$plot.title$family)+
    geom_label(data=v,aes(x=.19,y=.905*(a0+a1)/2+.095*(b0+b1)/2,label=stamp),
               colour=pal[2],fill=bg,size=3.3,fontface="bold",linewidth=.18)+
    annotate("text",x=c(0,1),y=m*1.10,label=c("词典常类","语境词类"),colour=pal[1],size=4.1,fontface="bold")+
    scale_fill_manual(values=c("FALSE"=soft(pal[1],.67),"TRUE"=pal[2]),guide="none")+
    coord_cartesian(xlim=c(-.235,1.235),ylim=c(-m*.035,m*1.17),expand=FALSE)+
    labs(x=NULL,y=NULL,title="一词入句，词类何从",subtitle=sprintf("名词共 %d 例，%d 例在语境中改作他类。带宽对应词次。",sum(a$n[a$base=="NOUN"]),sum(v$n[v$base=="NOUN"])),
         caption=sprintf("自拟标注  /  共 %d 例，保留 %d 例。图示类别对应关系，不判定具体活用机制。",nrow(d),m))+
    s+theme(axis.text=element_blank(),axis.ticks=element_blank(),axis.line.x=element_blank(),
            axis.line.y=element_blank(),panel.grid.major.y=element_blank())
}
