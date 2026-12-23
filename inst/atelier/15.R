# 15  八个点能说明多大范围？  /  经纬度比例符号图
# 仅从通过最低人数门槛的 regions 取点。按平均纬度进行局部纵横比修正，跨大范围时应改用投影。
# 所有地点都是虚构的聚合中心。无采样处不插值，不代表行政区域的实际变体率。
draw <- function(d, theme="ocean", purpose="presentation", styled=TRUE, min_speakers=5) {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  g <- run_task("map",d,min_speakers=min_speakers)$tables
  a <- g$regions
  if (!styled) return(ggplot(a,aes(lon,lat,colour=rate))+geom_point(size=4)+labs(x="经度",y="纬度"))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  a$name <- sprintf("%s   %d/%d",sub("Site ","",a$region),a$hits,a$total)
  ggplot(a,aes(lon,lat))+
    geom_point(aes(fill=rate,size=speakers),shape=21,stroke=.68,colour=pal[1])+
    geom_text(aes(label=name),nudge_y=-.45,colour=ink,size=3.38,fontface="bold")+
    scale_size_area(max_size=10,guide="none")+
    scale_fill_gradient(low=bg,high=pal[1],limits=c(0,1),breaks=seq(0,1,.25),
                        labels=function(x) paste0(x*100,"%"),name="命中比例")+
    scale_x_continuous(limits=c(110.7,119.1),breaks=seq(111,119,2),labels=function(x) paste0(x,"°E"))+
    scale_y_continuous(limits=c(28,34),breaks=28:34,labels=function(x) paste0(x,"°N"))+
    coord_fixed(ratio=1/cos(mean(a$lat)*pi/180))+
    labs(x=NULL,y=NULL,title=sprintf("%d 个样点上的变体选择",nrow(a)),
         subtitle="颜色表示比例，面积对应说话人数。字母旁标出命中数与总数。",
         caption=sprintf("虚构样点  /  每点至少 %d 人，隐藏 %d 处。仅作局部经纬示意，不推断未采样区域。",min_speakers,g$audit$suppressed))+
    s+theme(axis.text=element_text(size=8.7),legend.key.height=grid::unit(18,"pt"))
}
