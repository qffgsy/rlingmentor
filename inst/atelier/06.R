# 06  通信词汇的消长  /  展览式折线海报
# 每期先算 hits / total 再换算每万词。只给末期加直接标签，并将词名和末期频率写在一起。
# 这是自拟教学序列，不能把线段交点解释为词汇替代的确切年份。
draw <- function(d, theme="editorial", purpose="artistic", styled=TRUE, terms=c("书信","电报","电话")) {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  a <- d[d$token %in% terms,]
  stopifnot(length(unique(terms))==3L,setequal(a$token,terms),all(a$total>0))
  a$rate <- a$hits/a$total*10000
  a$token <- factor(a$token,levels=terms)
  if (!styled) return(ggplot(a,aes(year,rate,group=token,colour=token))+geom_line()+labs(x="年份",y="每万词"))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  b <- a[a$year==max(a$year),]
  ggplot(a,aes(year,rate,colour=token,group=token))+
    geom_hline(yintercept=c(0,25,50,75,100),colour=soft(ink,.12),linewidth=.33)+
    geom_line(linewidth=1.18,lineend="round")+
    geom_point(aes(shape=token),size=2.75)+
    geom_text(data=b,aes(label=paste(token,rate,sep="  ")),nudge_x=3.3,hjust=0,fontface="bold",size=4)+
    scale_colour_manual(values=pal[c(1,2,5)])+scale_shape_manual(values=c(16,17,15))+
    scale_x_continuous(breaks=c(seq(1900,2000,20),2010),limits=c(1898,2030),expand=c(0,0))+
    scale_y_continuous(breaks=seq(0,100,25),expand=expansion(add=c(4,3)))+
    labs(title="通信的词，百年的线",subtitle="1900 – 2010     /     三个词的每万词频率，十年取一个时间点",
         x=NULL,y=NULL,caption="历时示意  /  各期均为一万词的自拟样本。点是样本，线只连接相邻两期。")+
    s+theme(legend.position="none",panel.grid=element_blank(),panel.grid.major.x=element_blank(),
            axis.line=element_blank(),axis.line.x=element_blank(),
            plot.title=element_text(size=26,colour=pal[1]),plot.subtitle=element_text(colour=pal[2]))
}
