# 08  一圈词之间的联系  /  无向弦图
# 先求各节点加权度，再为每一条边分别分配两端弧长。用二次贝塞尔曲线闭合成带。
# 同一条无向边会在外圈两端各计一次，外圈总值等于总边权的两倍。
draw <- function(d, theme="ink", purpose="artistic", styled=TRUE, target="书", window=2) {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  g <- run_task("network",d,target=target,window=window)$tables
  e <- g$edges
  if (!styled) return(ggplot(e,aes(weight,reorder(paste(from,to,sep=" · "),weight)))+geom_col()+labs(x="共现次数",y=NULL))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  words <- g$nodes$token
  mass <- vapply(words,function(w) sum(e$weight[e$from==w | e$to==w]),numeric(1))
  unit <- (2*pi-.068*length(words))/sum(mass)
  start <- c(0,head(cumsum(mass*unit+.068),-1))
  start <- start-mass[1]*unit/2
  names(start) <- names(mass)
  end <- start+unit*mass
  arc <- function(a,b,r=1) {
    z <- seq(a,b,length.out=40)
    data.frame(x=sin(z)*r,y=cos(z)*r)
  }
  curve <- function(a,b) {
    t <- seq(0,1,length.out=84)
    data.frame(x=(1-t)^2*sin(a)+t^2*sin(b),y=(1-t)^2*cos(a)+t^2*cos(b))
  }
  cursor <- start
  ribbons <- vector("list",nrow(e))
  for (i in seq_len(nrow(e))) {
    a <- e$from[i]; b <- e$to[i]; l <- cursor[a]; r <- cursor[b]
    w <- unit*e$weight[i]
    ribbons[[i]] <- transform(rbind(arc(l,l+w),curve(l+w,r),arc(r,r+w),curve(r+w,l)),
                              id=i,focus=target %in% c(a,b))
    cursor[c(a,b)] <- cursor[c(a,b)]+w
  }
  stopifnot(max(abs(cursor-end))<1e-7)
  outer <- do.call(rbind,lapply(words,function(w)
    transform(rbind(arc(start[w],end[w],1.02),arc(end[w],start[w],1.095)),word=w,focus=w==target)))
  ang <- (start+end)/2
  lab <- data.frame(x=1.25*sin(ang),y=1.25*cos(ang),name=paste(words,mass))
  ggplot()+
    geom_polygon(data=do.call(rbind,ribbons),aes(x,y,group=id,fill=focus,alpha=focus),colour=bg,linewidth=.18)+
    geom_polygon(data=outer,aes(x,y,group=word,fill=focus))+
    geom_text(data=lab,aes(x,y,label=name),size=3.8,colour=ink,family=s$plot.title$family)+
    scale_alpha_manual(values=c("TRUE"=.66,"FALSE"=.30),guide="none")+
    scale_fill_manual(values=c("TRUE"=pal[2],"FALSE"=pal[1]),guide="none")+
    coord_equal(xlim=c(-1.53,1.53),ylim=c(-1.36,1.36),expand=FALSE)+
    labs(x=NULL,y=NULL,title=paste0("与“",target,"”相逢"),subtitle="弦越宽，共现越频繁。词旁数字为相接各边的权重之和。",
         caption=sprintf("合成语料  /  同句每侧 %d 词，%d 条无向边。外圈总数为总边权的两倍。",window,nrow(e)))+
    s+theme(axis.title=element_blank(),axis.text=element_blank(),axis.line=element_blank(),
            axis.line.x=element_blank(),axis.line.y=element_blank(),axis.ticks=element_blank())
}
