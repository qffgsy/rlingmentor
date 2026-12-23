# 05  一个词占了多少？  /  棒棒糖排行
# 先在全语料求次数和比例，再取前八名。端点右侧以 geom_text 写次数。
# 分母是完整语料。名次相同要保留并列，不用高频判断某组特有。
draw <- function(d, theme="editorial", purpose="presentation", styled=TRUE, top=8) {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  stopifnot(is.numeric(top),length(top)==1,top>=2,top<=10,top==floor(top))
  a <- frequency_rank(d,by_group=FALSE,top=top)
  a$word <- factor(a$token,levels=rev(a$token))
  if (!styled) return(ggplot(a,aes(word,n))+geom_col()+labs(x="词形",y="次数"))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  a$mark <- ifelse(a$n==max(a$n),pal[2],pal[1])
  ggplot(a,aes(n,word,colour=mark))+
    geom_segment(aes(x=0,xend=n,yend=word),linewidth=.92,alpha=.8)+
    geom_point(size=3.7)+geom_text(aes(label=n),nudge_x=max(a$n)*.029,hjust=0,size=4,fontface="bold")+
    scale_colour_identity()+scale_x_continuous(expand=expansion(mult=c(.01,.11)))+
    labs(title=sprintf("每百个词中，约有 %.0f 个“%s”",100*a$n[1]/a$N[1],a$token[1]),
         subtitle=sprintf("合并 %d 篇文档后，按原始次数排列前 %d 名。",length(unique(d$doc_id)),top),
         x="出现次数",y=NULL,caption=sprintf("合成语料  /  共 %s 个词次。保留并列名次，未过滤功能词。",format(nrow(d),big.mark=",")))+
    s+theme(axis.text.y=element_text(size=12.4,face="bold",colour=ink))
}
