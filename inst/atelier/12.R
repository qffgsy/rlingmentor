# 12  “书”在篇中哪里出现？  /  相对位置条带
# 读取 positions 的 fraction，即词位中心与总词数之比。文档轴来自完整 documents 表。
# 统一的是相对长度。两枚红标的实际词距要用原始 position 计算。
draw <- function(d, theme="japanese", purpose="presentation", styled=TRUE, target="书") {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  g <- run_task("positions",d,target=target)$tables
  a <- g$documents
  h <- g$hits
  if (!styled) return(ggplot(a,aes(doc_id,n))+geom_col()+labs(x="文档",y="次数"))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  a$row <- rev(seq_len(nrow(a)))
  h$row <- a$row[match(h$doc_id,a$doc_id)]
  ggplot(a)+
    geom_segment(aes(x=0,xend=1,y=row,yend=row),colour=soft(ink,.34),linewidth=.5)+
    geom_segment(data=h,aes(x=fraction,xend=fraction,y=row-.2,yend=row+.2),
                 colour=pal[2],lineend="butt",linewidth=1.65)+
    geom_text(aes(x=1.12,y=row,label=sprintf("%d / %d",n,N)),colour=ink,size=3.8)+
    scale_y_continuous(breaks=a$row,labels=paste("篇",a$doc_id),limits=c(.52,nrow(a)+.52))+
    scale_x_continuous(breaks=c(0,.25,.5,.75,1),labels=c("篇首","25%","50%","75%","篇末"),
                       limits=c(-.02,1.2),expand=c(0,0))+
    labs(title=sprintf("“%s”分布在 %d 篇中的 %d 篇",target,nrow(a),sum(a$n>0)),
         subtitle="每条横线是一篇文档。短竖线标出命中位置，右端是命中次数与篇长。",x=NULL,y=NULL,
         caption="合成语料  /  用词位中心除以篇长。等长线段表示相对位置，实际篇长不同。")+
    s+theme(axis.line.x=element_blank(),axis.ticks=element_blank())
}
