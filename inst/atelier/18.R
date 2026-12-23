# 18  元音的散点与中心  /  元音空间标本图
# 先由 vowel_summary 计算说话人均值和等权中心，再用 scale_x_reverse 与 scale_y_reverse。线是均值之间的连线。
# 中心按说话人等权，连线没有时间顺序。示意连线不能解释成发音轨迹或置信范围。
draw <- function(d, theme="botanical", purpose="artistic", styled=TRUE) {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  z <- run_task("vowel_summary",d)$tables
  m <- z$centres
  u <- merge(z$speakers,m[c("vowel","F2_mean","F1_mean")],by="vowel",suffixes=c("","_c"))
  if (!styled) return(ggplot(d,aes(F2,F1,colour=vowel))+geom_point()+scale_x_reverse()+scale_y_reverse()+
    labs(x="F2（Hz）",y="F1（Hz）"))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  m$txt <- paste0("/",m$vowel,"/")
  ggplot()+
    geom_point(data=d,aes(F2,F1,colour=vowel,shape=vowel),alpha=.46,size=2.1)+
    geom_segment(data=u,aes(F2_mean,F1_mean,xend=F2_mean_c,yend=F1_mean_c,colour=vowel),
                 linewidth=.48,alpha=.78)+
    geom_point(data=m,aes(F2_mean,F1_mean,fill=vowel),shape=21,colour=bg,size=4,stroke=1)+
    geom_text(data=m,aes(F2_mean,F1_mean-122,label=txt,colour=vowel),family="serif",size=6.2,fontface="bold.italic")+
    geom_text(data=m,aes(F2_mean,F1_mean+102,label=sprintf("%.0f / %.0f",F2_mean,F1_mean)),
              colour=ink,size=3.25)+
    scale_colour_manual(values=pal[c(1,2,4)])+scale_fill_manual(values=pal[c(1,2,4)])+
    scale_shape_manual(values=c(17,16,15))+
    scale_x_reverse(expand=expansion(mult=.12))+scale_y_reverse(expand=expansion(mult=.11))+
    labs(title="三个元音的声学位置",subtitle="浅色点对应单次发音，深色圆点是说话人等权中心。数字依次标出 F2、F1。",
         x="第二共振峰 F2（Hz）",y="第一共振峰 F1（Hz）",
         caption=sprintf("合成发音  /  %d 位说话人，%d 次发音。细线连接说话人均值与中心，两轴均反向。",length(unique(d$speaker_id)),nrow(d)))+
    s+theme(legend.position="none",panel.grid.major.x=element_line(colour=soft(ink,.08),linewidth=.25))
}
