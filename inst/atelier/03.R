# 03  区间是否跨过零？  /  系数森林图
# 用 lower 和 upper 定位两端，依据上下界判断是否包含零。没有从点估计猜误差。
# 主效应按参考水平解释。所给区间是模型系数区间，不是单个学习者的预测区间。
draw <- function(d, theme="journal", purpose="scientific", styled=TRUE) {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  e <- run_task("forest",d)$table
  a <- e[e$term!="Intercept",]
  if (!styled) return(ggplot(a,aes(term,estimate))+geom_col()+labs(x=NULL,y="估计值"))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  a$term <- factor(a$term,levels=rev(a$term))
  a$cross <- a$lower<=0 & a$upper>=0
  a$ci <- sprintf("%.2f   [%.2f, %.2f]",a$estimate,a$lower,a$upper)
  ggplot(a,aes(estimate,term))+
    geom_vline(xintercept=0,linetype=2,linewidth=.4,colour=ink)+
    geom_segment(aes(x=lower,xend=upper,yend=term),linewidth=.55,colour=pal[1])+
    geom_point(aes(fill=cross),shape=22,size=3,stroke=.85,colour=pal[1])+
    scale_fill_manual(values=c("FALSE"=pal[1],"TRUE"=bg),guide="none")+
    geom_text(aes(label=ci),x=16.8,hjust=1,size=3.25,family="serif",colour=ink)+
    scale_y_discrete(labels=c("B vs A"="组别 B - A","Practice"="练习量","Interaction"="组别 × 练习量"))+
    scale_x_continuous(breaks=seq(0,8,2),limits=c(-1.3,17),expand=expansion(mult=.025))+
    labs(title="组别主效应的区间包含零",subtitle="方块表示系数，横线表示 95% 区间。右侧列出估计值与区间端点。",
         x="得分变化（分）",y=NULL,caption=sprintf("教学模型  /  参照为 A 组、练习量 0。截距 %.2f 分，单独报告。",e$estimate[e$term=="Intercept"]))+
    s+theme(axis.ticks.y=element_blank(),axis.text.y=element_text(size=9.5))
}
