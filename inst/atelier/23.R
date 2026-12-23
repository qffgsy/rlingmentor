# 23  八个人的声线  /  双因素轨迹分面
# 从 f0 的 measurements 取出原始有声测量，按 line_id 分段，再用 facet_grid 分隔条件与说话人。
# 归一化时间不等于绝对时长。曲线是同一发音内的重复测量。
draw <- function(d, theme="rhythm", purpose="artistic", styled=TRUE, stroke=.54) {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  a <- run_task("f0",d)$tables$measurements
  a$track <- factor(a$condition,levels=c("Rising","Falling"),labels=c("升调","降调"))
  if (!styled) return(ggplot(a,aes(time_norm,F0,group=line_id,colour=condition))+geom_line()+labs(x="相对时间",y="Hz"))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  ggplot(a,aes(time_norm,F0,group=line_id,colour=track))+
    geom_hline(yintercept=c(160,200,240),colour=soft(ink,.16),linewidth=.24)+
    geom_line(linewidth=stroke,alpha=.8)+
    geom_point(data=a[a$time_norm %in% c(0,1),],size=1.05)+
    facet_grid(track~speaker_id)+
    scale_colour_manual(values=pal[2:3],guide="none")+
    scale_x_continuous(breaks=0:1,labels=c("0","1"),expand=expansion(mult=.1))+
    scale_y_continuous(breaks=c(160,200,240),expand=expansion(mult=.14))+
    labs(x="归一化时间",y="F0（Hz）",title="声  线  的  节  奏",
         subtitle=sprintf("%d 位说话人，每格 3 次发音。上排升调，下排降调。",length(unique(a$speaker_id))),
         caption="合成测量  /  所有面板共用纵轴。仅连接同次发音的相邻有声观测。")+
    s+theme(panel.grid.major.x=element_blank(),panel.spacing.x=grid::unit(9,"pt"),
            panel.background=element_rect(fill=soft(ink,.05),colour=NA),
            strip.text.y=element_text(angle=0,margin=margin(l=6)),strip.text.x=element_text(size=9))
}
