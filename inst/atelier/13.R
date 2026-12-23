# 13  两组反应时如何分布？  /  半密度雨云图
# 先过滤错误与越界试次，再为两个条件使用相同带宽。重复值的错位由原始顺序固定。
# 这是试次描述。不能把 86 个重复试次当成 86 位被试用于推断。
draw <- function(d, theme="nordic", purpose="scientific", styled=TRUE, upper=2000) {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  r <- rt_summary(d,lower=200,upper=upper)
  a <- r$filtered
  if (!styled) return(ggplot(a,aes(condition,rt_ms))+geom_boxplot()+labs(x=NULL,y="反应时（ms）"))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  a$y <- as.numeric(factor(a$condition,levels=c("B","A")))
  a$row <- a$y-.14-.20*((seq_len(nrow(a))*17)%%37)/36
  groups <- split(a,a$condition)
  stopifnot(length(groups)==2L,all(vapply(groups,nrow,integer(1))>=3))
  q <- do.call(rbind,lapply(groups,function(x) {
    m <- quantile(x$rt_ms,c(.25,.5,.75),names=FALSE)
    data.frame(y=x$y[1],lo=m[1],mid=m[2],hi=m[3])
  }))
  ridges <- do.call(rbind,lapply(groups,function(x) {
    den <- density(x$rt_ms,bw=18,from=min(a$rt_ms)-50,to=max(a$rt_ms)+50,n=256)
    data.frame(condition=x$condition[1],y=x$y[1],x=den$x,h=den$y)
  }))
  ridges$top <- ridges$y+.51*ridges$h/max(ridges$h)
  ggplot(ridges)+
    geom_ribbon(aes(x=x,ymin=y,ymax=top,fill=condition),alpha=.26)+
    geom_line(aes(x=x,y=top,colour=condition),linewidth=.68)+
    geom_point(data=a,aes(rt_ms,row,colour=condition),alpha=.8,size=1.45)+
    geom_segment(data=q,aes(x=lo,xend=hi,y=y,yend=y),colour=ink,linewidth=1.25,lineend="round")+
    geom_point(data=q,aes(mid,y),shape=21,stroke=.8,colour=ink,fill=bg,size=2.9)+
    geom_text(data=q,aes(x=max(a$rt_ms)+33,y=y+.19,label=sprintf("%.0f ms",mid)),
              size=3.6,colour=ink,fontface="bold")+
    scale_colour_manual(values=pal[1:2])+scale_fill_manual(values=pal[1:2])+
    scale_y_continuous(breaks=1:2,labels=c("条件 B","条件 A"),expand=expansion(add=.12))+
    labs(title="两个条件的反应时分布",subtitle="曲线是密度，短横线为中间 50% 的范围，空心点和右侧数字标出中位数。",
         x="正确试次的反应时（ms）",y=NULL,caption=sprintf("合成试次  /  保留 %d 例，共 %d 例。阈值 200 至 %g ms，核带宽 18 ms。",nrow(a),nrow(d),upper))+
    s+theme(legend.position="none",panel.grid.major.y=element_blank(),
            panel.grid.major.x=element_line(colour=soft(ink,.10),linewidth=.3))
}
