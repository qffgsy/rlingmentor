# 10  “书”的六个邻词  /  中心共现网络
# 用 edges 两端是否包含目标词建立逻辑变量，手算中心度并和 nodes 的 degree 对照。
# 布局不表示语义距离，关联也不能推出词义或语法依存。
draw <- function(d, theme="song", purpose="presentation", styled=TRUE, target="书", window=2, seed=42) {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  z <- run_task("network",d,target=target,window=window,seed=seed)
  e <- z$tables$edges
  n <- z$tables$nodes
  if (!styled) return(ggplot()+geom_segment(data=e,aes(x,y,xend=xend,yend=yend))+
    geom_label(data=n,aes(x,y,label=token))+coord_equal()+labs(x=NULL,y=NULL))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  e$direct <- e$from==target | e$to==target
  stopifnot(sum(e$direct)==n$degree[n$token==target])
  a <- e[e$direct,]
  # 两端正好相对的邻词边必须绕开中心，否则会被实线盖住。
  across <- !e$direct & abs(e$x+e$xend)<1e-7 & abs(e$y+e$yend)<1e-7
  top <- a[a$weight==max(a$weight),]
  top <- paste(ifelse(top$from==target,top$to,top$from),collapse="、")
  on <- n[n$role=="Target",]
  off <- n[n$role!="Target",]
  ggplot()+
    geom_segment(data=e[!e$direct & !across,],aes(x,y,xend=xend,yend=yend,linewidth=weight),
                 colour=soft(ink,.68),linetype=3)+
    geom_curve(data=e[across,],aes(x,y,xend=xend,yend=yend,linewidth=weight),
               colour=soft(ink,.68),linetype=3,curvature=-.32)+
    geom_segment(data=a,aes(x,y,xend=xend,yend=yend,linewidth=weight),colour=pal[1],alpha=.8)+
    geom_point(data=off,aes(x,y),size=12,shape=21,colour=pal[1],fill=bg,stroke=.81)+
    geom_point(data=on,aes(x,y),size=14,shape=15,colour=pal[2])+
    geom_text(data=off,aes(x,y,label=token),size=5.6,colour=ink,family=s$plot.title$family)+
    geom_text(data=on,aes(x,y,label=token),size=6.8,colour=bg,family=s$plot.title$family)+
    annotate("text",x=1.56,y=.58,label=sprintf("%02d",sum(e$direct)),size=11,family="serif",hjust=0,colour=pal[2])+
    annotate("text",x=1.56,y=.29,label="个邻词与中心直连",size=4,hjust=0,colour=ink)+
    annotate("segment",x=1.56,xend=2.94,y=.09,yend=.09,colour=soft(ink,.42),linewidth=.34)+
    annotate("text",x=1.56,y=-.16,label=paste0("共现最多  /  ",top),size=4,hjust=0,colour=ink)+
    annotate("text",x=1.56,y=-.46,label=paste0("最强边权  /  ",max(a$weight)),size=4,hjust=0,colour=ink)+
    scale_linewidth_continuous(range=c(.46,1.5),guide="none")+
    coord_equal(xlim=c(-1.44,3.23),ylim=c(-1.26,1.26),expand=FALSE)+
    labs(title=paste0("围绕“",target,"”的词"),subtitle=sprintf("%d 条实线直接连接中心，%d 条虚线连接邻词。线越粗，共现次数越多。",sum(e$direct),sum(!e$direct)),
         x=NULL,y=NULL,caption=sprintf("合成语料  /  同句每侧 %d 词，布局种子 %d。节点的距离不表示语义远近。",window,seed))+
    s+theme(axis.text=element_blank(),axis.ticks=element_blank(),axis.line.x=element_blank(),
            axis.line.y=element_blank(),panel.grid.major.y=element_blank())
}
