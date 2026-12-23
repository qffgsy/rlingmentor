# 07  山形里的第一共振峰  /  山脊密度图
# 用 density 计算 F1 核密度。按共同最大值缩放高度，沿分类轴错开，短线写回原始值。
# 这是一维分布，横轴为正常递增的 F1。元音空间图的反向双轴见作品 18。
draw <- function(d, theme="ink", purpose="artistic", styled=TRUE, bw=24) {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  check_vowels(d)
  if (!styled) return(ggplot(d,aes(F1,fill=vowel))+geom_histogram(bins=22)+labs(x="F1（Hz）",y="次数"))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  stopifnot(length(bw)==1L,is.finite(bw),bw>0)
  d$row <- match(d$vowel,c("a","u","i"))
  series <- do.call(rbind,lapply(split(d,d$vowel),function(q) {
    fit <- density(q$F1,bw=bw,from=120,to=1010,n=420)
    data.frame(vowel=q$vowel[1],row=q$row[1],hz=fit$x,h=fit$y)
  }))
  series$peak <- series$row+.82*series$h/max(series$h)
  m <- aggregate(F1~vowel+row,d,median)
  ggplot(series)+
    geom_ribbon(aes(hz,ymin=row,ymax=peak,group=vowel,fill=vowel),alpha=.74)+
    geom_line(aes(hz,peak,group=vowel),colour=pal[1],linewidth=.42)+
    geom_segment(data=d,aes(x=F1,xend=F1,y=row-.12,yend=row-.03),colour=ink,linewidth=.38,alpha=.6)+
    geom_segment(data=m,aes(x=F1,xend=F1,y=row-.17,yend=row+.22),colour=pal[2],linewidth=.8)+
    geom_text(data=m,aes(x=F1+95,y=row+.34,label=sprintf("%.1f",F1)),colour=pal[2],size=3.4,family="serif")+
    scale_y_continuous(breaks=1:3,labels=c("/a/","/u/","/i/"),expand=expansion(add=.17))+
    scale_fill_manual(values=c(pal[1],soft(pal[1],.67),pal[3]),guide="none")+
    scale_x_continuous(breaks=seq(200,1000,200),expand=c(0,0))+
    labs(title="三座声峰",subtitle="短线是发音，朱线是中位数。山脊越高，该处的发音越集中。",
         x="第一共振峰 F1（Hz）",y=NULL,caption=sprintf("合成发音  /  每类 24 次。高斯核带宽 %g Hz，三条密度曲线共用高度比例。",bw))+
    s+theme(axis.text.y=element_text(size=12,face="italic"),axis.line.y=element_blank())
}
