# 01  谁的分数下降了？  /  配对哑铃图
# 先提取 pairs，再用 geom_segment 连接同一个人的两个分数。分面只释放纵轴。
# 两名缺测者没有进入配对。不能由两组组内显著性判定组间差异。
draw <- function(d, theme="academic", purpose="scientific", styled=TRUE) {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  z <- prepost_analysis(d)
  a <- z$pairs
  if (!styled) return(ggplot(a,aes(pre,post,colour=group))+geom_point(size=2)+
    geom_abline(slope=1,intercept=0)+coord_equal()+labs(x="前测",y="后测",title="前后测分数"))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  a$id <- factor(a$participant_id,levels=a$participant_id[order(a$change,a$pre)])
  a$delta <- ifelse(a$change==0,"0",sprintf("%+d",a$change))
  a$tone <- ifelse(a$change<0,pal[2],pal[1])
  ggplot(a,aes(y=id))+
    geom_segment(aes(x=pre,xend=post,yend=id,colour=tone),linewidth=.85)+
    geom_point(aes(x=pre,colour=tone),shape=21,size=2.8,fill=bg,stroke=.85)+
    geom_point(aes(x=post,colour=tone),shape=16,size=2.35)+
    geom_text(aes(x=87,label=delta,colour=tone),hjust=1,size=3.2,fontface="bold")+
    scale_colour_identity()+facet_wrap(~group,scales="free_y",nrow=1)+
    scale_x_continuous(limits=c(57,88),breaks=seq(60,80,5))+
    labs(title=sprintf("%d 人有完整配对，其中 %d 人后测下降",nrow(a),sum(a$change<0)),
         subtitle="空心为前测，实心为后测。每行右侧标明后测减前测的分数。",
         x="测验得分",y=NULL,caption=sprintf("教学数据  /  A、B 两组分别排序，排除 %d 名缺测者。",nrow(z$excluded)))+
    s+theme(panel.grid.major.y=element_blank(),panel.grid.major.x=element_line(colour=soft(ink,.14),linewidth=.26),
            strip.text=element_text(hjust=0,face="bold"))
}
