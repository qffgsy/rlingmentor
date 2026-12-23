# 21  一天里的听读时间  /  周期极坐标点图
# 把每小时转换为 2π / 24 的等角步长，从同一个零值圆环量取径向长度。用固定纵横比保持圆形。
# 小时可循环，普通历时年份不能这样首尾相接。每小时的会话数不等于独立学习者人数。
draw <- function(d, theme="geometry", purpose="artistic", styled=TRUE, step=6) {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  stopifnot(setequal(d$hour,0:23),nrow(d)==24,all(d$sessions>=0))
  if (!styled) return(ggplot(d,aes(hour,sessions))+geom_col()+labs(x="小时",y="听读次数"))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  theta <- 2*pi*d$hour/24
  stopifnot(step %in% c(2,3,4,6),all(is.finite(d$sessions)),max(d$sessions)>0)
  # 每段从同一个零值环起算，保留小数值处的读图空间。
  cap <- max(10,ceiling(max(d$sessions)/10)*10)
  unit <- cap/50
  start <- 15
  d$x0 <- sin(theta)*start
  d$y0 <- cos(theta)*start
  d$x <- sin(theta)*(d$sessions/unit+start)
  d$y <- cos(theta)*(d$sessions/unit+start)
  d$high <- d$sessions==max(d$sessions)
  u <- seq(0,2*pi,length.out=361)
  ticks <- seq(0,50,10)
  rings <- do.call(rbind,lapply(ticks,function(j)
    data.frame(x=(j+start)*sin(u),y=(j+start)*cos(u),r=j)))
  m <- d[d$hour%%step==0,]
  m$u <- 2*pi*m$hour/24
  peak <- d[d$high,]
  tick_labels <- data.frame(x=(ticks+start)*sin(pi*3/16),y=(ticks+start)*cos(pi*3/16),
                     n=format(ticks*unit,trim=TRUE))
  tick_labels$x[1] <- 0
  tick_labels$y[1] <- start-3.5
  ggplot()+
    geom_path(data=rings,aes(x,y,group=r),colour=soft(ink,.25),linewidth=.31)+
    geom_path(data=rings[rings$r==0,],aes(x,y),colour=soft(ink,.6),linewidth=.5)+
    geom_segment(data=d,aes(x=x0,y=y0,xend=x,yend=y,colour=high),linewidth=.52)+
    geom_point(data=d,aes(x,y,colour=high,shape=high,size=high))+
    geom_text(data=m,aes(x=73*sin(u),y=73*cos(u),label=sprintf("%02d 时",hour)),colour=ink,size=3.4)+
    geom_text(data=tick_labels,aes(x,y,label=n),size=2.85,colour=ink)+
    annotate("text",x=0,y=1.7,label="24",size=6,family="serif",colour=pal[1])+
    annotate("text",x=0,y=-5.3,label="小时",size=2.7,colour=ink)+
    scale_colour_manual(values=c("FALSE"=pal[1],"TRUE"=pal[2]),guide="none")+
    scale_shape_manual(values=c("FALSE"=16,"TRUE"=18),guide="none")+
    scale_size_manual(values=c("FALSE"=1.75,"TRUE"=4.6),guide="none")+
    coord_equal(xlim=c(-86,86),ylim=c(-79,78),expand=FALSE)+
    ggplot2::labs(title=sprintf("听读高峰在 %s 时，共 %d 次",paste(peak$hour,collapse="、"),peak$sessions[1]),
         subtitle=sprintf("从午夜顺时针阅读。内圈为零，每向外一圈增加 %g 次。",10*unit),
         x=NULL,y=NULL,caption="模拟学习日志  /  线长表示会话数，菱形表示最高值。逐小时计数见原表。")+
    s+theme(panel.border=element_blank(),panel.grid.major.x=element_blank(),panel.grid.major.y=element_blank(),
            axis.text=element_blank(),axis.ticks=element_blank(),axis.line.x=element_blank(),axis.line.y=element_blank(),plot.title=element_text(hjust=.5),
            plot.subtitle=element_text(hjust=.5),plot.caption=element_text(hjust=.5))
}
