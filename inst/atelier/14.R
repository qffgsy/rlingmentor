# 14  每篇文档的六种成分  /  分组特征热图
# 用行和作为六类特征的分母，再转成长表。此图直接读取特征，不把原始比例叫作主成分。
# 分母限于这六类。整百分比经过四舍五入，一行显示值之和可能偏离 100。
draw <- function(d, theme="nordic", purpose="scientific", styled=TRUE) {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  cols <- c("Noun","Verb","Pronoun","Adverb","Number","Adjective")
  mat <- as.matrix(data.frame(lapply(d[cols],as.numeric)))
  stopifnot(all(is.finite(mat)),all(mat>=0),all(rowSums(mat)>0))
  ratio <- mat/rowSums(mat)
  a <- data.frame(doc=d$doc_id,group=d$group,word=rep(cols,each=nrow(d)),p=as.vector(ratio))
  if (!styled) return(ggplot(a,aes(word,doc,fill=p))+geom_tile()+labs(x=NULL,y="文档"))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  a$doc <- factor(a$doc,levels=rev(d$doc_id))
  a$word <- factor(a$word,levels=cols,labels=c("名词","动词","代词","副词","数词","形容词"))
  a$group <- factor(a$group,levels=c("Reports","Stories","Dialogue"),labels=c("报告","叙事","对话"))
  ggplot(a,aes(word,doc))+
    geom_tile(aes(fill=p),width=.97,height=.92)+
    geom_text(aes(label=sprintf("%.0f",100*p),colour=p>max(p)*.61),size=3.15)+
    scale_fill_gradient(low=soft(pal[1],.06),high=pal[1],limits=c(0,max(a$p)),guide="none")+
    scale_colour_manual(values=c("FALSE"="#101820","TRUE"="#FFFFFF"),guide="none")+
    scale_x_discrete(position="top",expand=expansion(add=.5))+
    scale_y_discrete(expand=expansion(add=.5))+
    facet_grid(group~.,scales="free_y",space="free_y")+
    labs(title="同一文体中，也有不同的词类组合",subtitle="横向读一篇的构成，纵向比较同类词的份额。格内数值为百分比。",
         x=NULL,y=NULL,caption="合成语料  /  分母为该篇六类词次之和。格内取整，细小差异请查原表。")+
    s+theme(panel.grid.major.y=element_blank(),panel.spacing=grid::unit(6,"pt"),
            strip.text.y=element_text(angle=0,margin=margin(4,6,4,6)),axis.text=element_text(size=9.5))
}
