# 11  同组的人都进步了吗？  /  分组斜率图
# 把 pairs 转成长表，按 participant_id 连线，均值只用完整配对重新估算。
# 个体重合时人数不能靠线条计数。组间增量差及区间要回到 contrast 表。
draw <- function(d, theme="japanese", purpose="scientific", styled=TRUE, alpha=.58) {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  z <- prepost_analysis(d)
  a <- z$pairs
  v <- rbind(transform(a,t=1,score=pre),transform(a,t=2,score=post))
  m <- aggregate(score~t+group,v,mean)
  if (!styled) return(ggplot(m,aes(factor(t),score,fill=group))+geom_col(position="dodge")+labs(x="1 前测，2 后测",y="均分"))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  ggplot(v,aes(t,score))+
    geom_line(aes(group=participant_id),colour=pal[1],alpha=alpha,linewidth=.38)+
    geom_point(colour=pal[1],size=1.35)+
    geom_line(data=m,colour=pal[2],linewidth=1.18)+
    geom_point(data=m,colour=pal[2],size=2.6)+
    geom_text(data=m,aes(x=ifelse(t==1,.84,2.16),label=sprintf("%.1f",score)),
              colour=pal[2],size=3.55,fontface="bold")+
    scale_x_continuous(breaks=1:2,labels=c("前测","后测"),limits=c(.69,2.31),expand=c(0,0))+
    facet_wrap(~group)+labs(title="均值都升高，个人走向各不相同",x=NULL,y="得分",
         subtitle=sprintf("完整配对 %d 人。细线连接个人前后测，粗线连接组内均值。",nrow(a)),
         caption="合成测验  /  仅保留两次都有分数的参与者。两组纵轴相同。")+
    s+theme(strip.text=element_text(face="bold"),axis.ticks.x=element_blank())
}
