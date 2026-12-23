# 17  词类里长出了哪些词？  /  环形层次图
# 先对 pos 和 token 交叉计数，再以累积和划分弧段。各扇区直接用极坐标转平面坐标。
# 按圆心角比较数量，不用不同半径的面积比较。一个词可能以不同词性多次出现。
draw <- function(d, theme="botanical", purpose="artistic", styled=TRUE) {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  check_tokens(d)
  require_cols(d,"pos")
  a <- aggregate(list(n=rep(1,nrow(d))),d[c("pos","token")],sum)
  a <- a[order(a$pos,-a$n,a$token,method="radix"),]
  if (!styled) return(ggplot(a,aes(pos,n,fill=token))+geom_col()+labs(x=NULL,y="词次"))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  a$end <- cumsum(a$n)*2*pi/sum(a$n)
  a$start <- c(0,head(a$end,-1))
  b <- do.call(rbind,lapply(split(a,a$pos),function(q)
     data.frame(pos=q$pos[1],n=sum(q$n),start=min(q$start),end=max(q$end))))
  stopifnot(all(abs((b$end-b$start)/(2*pi)*nrow(d)-b$n)<1e-6))
  key <- c(NOUN="名词",PRON="代词",ADV="副词",PART="助词",VERB="动词",ADJ="形容词")
  b$name <- paste(key[b$pos],b$n)
  a$name <- paste(a$token,a$n)
  wedges <- function(tab,inner,outer) do.call(rbind,lapply(seq_len(nrow(tab)),function(i) {
    ang <- seq(tab$start[i],tab$end[i],length.out=75)
    r <- rep(c(outer,inner),each=length(ang))
    u <- c(ang,rev(ang))
    data.frame(x=r*sin(u),y=r*cos(u),pos=tab$pos[i],piece=i)
  }))
  titles <- function(tab,r) {
    t <- (tab$start+tab$end)/2
    data.frame(x=r*sin(t),y=r*cos(t),label=tab$name)
  }
  ggplot()+
    geom_polygon(data=wedges(b,.36,.75),aes(x,y,fill=pos,group=piece),colour=bg,linewidth=.5)+
    geom_polygon(data=wedges(a,.755,1.03),aes(x,y,fill=pos,group=piece),alpha=.42,colour=bg,linewidth=.5)+
    geom_text(data=titles(b,.56),aes(x,y,label=label),size=3.1,colour=bg,fontface="bold")+
    geom_text(data=titles(a,1.165),aes(x,y,label=label),size=3.15,colour=ink)+
    annotate("text",x=0,y=.05,label=nrow(d),colour=pal[1],size=9,family="serif")+
    annotate("text",x=0,y=-.145,label="词次",colour=ink,size=3.4)+
    scale_fill_manual(values=pal[c(3,1,4,5,2,6)],guide="none")+
    coord_equal(xlim=c(-1.36,1.36),ylim=c(-1.28,1.28),expand=FALSE)+
    labs(title="词类与词形的年轮",subtitle="内圈读词类，外圈读词形。数字为词次，角度对应份额。",
         x=NULL,y=NULL,caption="合成语料  /  同一词形可有不同词性。比较角度，不比较内外环的面积。")+
    s+theme(axis.text=element_blank(),axis.ticks=element_blank(),axis.line.x=element_blank(),
            panel.grid.major.y=element_blank(),plot.title=element_text(hjust=.5),plot.subtitle=element_text(hjust=.5),
            plot.caption=element_text(hjust=.5))
}
