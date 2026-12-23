# 02  把重叠的发音摊开  /  蜂群图
# swarm 在局部寻找不会重叠的轨道，未给时长加随机噪声。分布中位数按发音计算。
# 同一说话人有多条记录。独立样本量不能写成全部发音次数。
draw <- function(d, theme="academic", purpose="scientific", styled=TRUE, gap=3.4) {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  a <- run_task("duration",d)$tables$measurements
  if (!styled) return(ggplot(a,aes(condition,duration_ms))+geom_boxplot()+labs(x=NULL,y="时长（ms）"))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  stopifnot(is.numeric(gap),length(gap)==1,is.finite(gap),gap>0)
  swarm <- function(x) {
    # 同轨点之间至少相隔 gap 毫秒，只移动纵坐标。
    lanes <- c(0,as.vector(rbind(seq_along(x),-seq_along(x))))
    ans <- rep(NA_real_,length(x))
    for (i in order(x)) {
      taken <- ans[!is.na(ans) & abs(x-x[i])<gap]
      ans[i] <- lanes[!lanes %in% taken][1]
    }
    ans
  }
  a$y <- ifelse(a$condition=="Long",2,1)
  a$off <- ave(a$duration_ms,a$condition,FUN=swarm)
  a$pos <- a$y+a$off*.31/max(1,max(abs(a$off)))
  m <- aggregate(duration_ms~condition+y,a,median)
  ggplot(a,aes(duration_ms,pos,colour=condition))+
    geom_hline(yintercept=c(1,2),colour=soft(ink,.14),linewidth=.3)+
    geom_point(size=2.15,alpha=.84)+
    geom_segment(data=m,aes(xend=duration_ms,y=y+.31,yend=y+.42),linewidth=.7)+
    geom_text(data=m,aes(y=y+.51,label=sprintf("%.1f ms",duration_ms)),size=3.4,fontface="bold")+
    scale_colour_manual(values=c(Long=pal[1],Short=pal[2]),guide="none")+
    scale_y_continuous(breaks=1:2,labels=c("短音","长音"),limits=c(.55,2.65))+
    labs(title="发音时长分布有重合，中心位置有差别",subtitle="每点代表一次发音，竖线标出该条件下所有发音的中位数。",
         x="时长（ms）",y=NULL,caption=sprintf("教学数据  /  %d 位说话人，%d 次发音。纵向错位仅用于分离相邻的点。",length(unique(a$speaker_id)),nrow(a)))+
    s+theme(panel.grid.major.y=element_blank())
}
