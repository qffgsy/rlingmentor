# 04  一条趋势线够吗？  /  三面板模型诊断
# 先为同一模型提取标准化残差和正态分位，再用 AAB 换行 AAC 使 A 面板贯穿两行。
# 残差外观不能证明独立性。重复测量需要在模型中体现采样结构。
draw <- function(d, theme="journal", purpose="scientific", styled=TRUE) {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  d$practice <- as.numeric(d$practice)
  d$score <- as.numeric(d$score)
  if (!styled) return(ggplot(d,aes(practice,score,colour=course))+geom_point()+labs(x="练习量",y="分数"))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  stopifnot(!anyDuplicated(d$id))
  fit <- lm(score ~ practice*course,data=d)
  a <- run_task("diagnostics",d)$table
  stopifnot(isTRUE(all.equal(as.numeric(fitted(fit)),a$fitted)))
  d$pred <- as.numeric(fitted(fit))
  side <- s+theme(plot.title=element_text(size=10,margin=margin(t=3,b=6,l=12)),plot.margin=margin(7,8,6,5),
                  axis.title=element_text(size=8),axis.text=element_text(size=7.6))
  p1 <- ggplot(d,aes(practice,score,colour=course))+
    geom_point(aes(shape=course),size=1.9,alpha=.79)+
    geom_line(aes(y=pred,linetype=course),linewidth=.65)+
    scale_colour_manual(values=pal[1:2])+
    labs(x="练习量",y="分数",shape=NULL,colour=NULL,linetype=NULL,title="原始观测与分组拟合")+
    side+theme(legend.position="bottom")
  p2 <- ggplot(a,aes(fitted,residual))+
    geom_hline(yintercept=0,colour=pal[2],linetype=2,linewidth=.4)+
    geom_point(size=1.25,colour=pal[1],alpha=.66)+
    labs(title="残差分布",x="拟合值",y="标准化残差")+side
  p3 <- ggplot(a,aes(normal,residual))+
    geom_abline(slope=1,intercept=0,colour=pal[2],linewidth=.4)+
    geom_point(size=1.1,colour=pal[1],alpha=.74)+
    labs(title="正态分位比较",x="理论分位",y="标准化残差")+side
  ling_compose(p1,p2,p3,layout="AAB\nAAC",tags=TRUE,widths=c(1,1,1.35),
               title="练习量、组别与得分",
               caption=sprintf("教学数据  /  每人一行，共 %d 人。线性模型纳入组别与练习量的交互项。",nrow(d)))
}
