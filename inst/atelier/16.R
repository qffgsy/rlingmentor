# 16  声调在何处交会？  /  说话人均值与区间带
# 先在说话人内部合并词项，再按每个时间点的说话人均值计算 t 区间。按 line_id 分组防止跨缺口连线。
# 逐点区间并非整条曲线的同时置信带。不能仅凭区间重合判断两条件显著性。
draw <- function(d, theme="ocean", purpose="scientific", styled=TRUE, level=.95) {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  g <- run_task("f0",d,level=level)$tables
  a <- g$trajectory
  if (!styled) return(ggplot(a,aes(time_norm,estimate,colour=condition))+geom_line()+
    labs(x="相对时间",y="F0（Hz）"))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  a$track <- factor(a$condition,levels=c("Rising","Falling"),labels=c("升调","降调"))
  ggplot(a,aes(time_norm,estimate,group=line_id))+
    geom_ribbon(aes(ymin=lower,ymax=upper,fill=track),alpha=.17,colour=NA)+
    geom_line(aes(colour=track,linetype=track),linewidth=.95)+
    geom_point(aes(colour=track,shape=track),size=2.15)+
    scale_colour_manual(values=pal[1:2])+scale_fill_manual(values=pal[1:2])+
    scale_shape_manual(values=c(16,17))+scale_linetype_manual(values=c(1,2))+
    scale_x_continuous(breaks=seq(0,1,.2),labels=function(x) paste0(round(x*100),"%"))+
    labs(title="两条基频轨迹在中段交会",subtitle=sprintf("线为说话人均值的平均，色带为各时间点的 %.0f%% t 区间。",100*level),
         x="归一化发音时间",y="基频 F0（Hz）",colour=NULL,fill=NULL,shape=NULL,linetype=NULL,
         caption=sprintf("合成录音测量  /  %d 位说话人，%d 个有声测量点。阴影不能用来替代整条曲线的检验。",length(unique(d$speaker_id)),g$audit$voiced))+
    s+theme(legend.position="top",legend.justification="left",legend.key.width=grid::unit(24,"pt"))
}
