# 24  通信词汇的节奏  /  历时点阵数据艺术
# scale_size_area 将面积映射到数值。末列单列显示末期读数，并区分真实零值与未测。
# 教学序列并非档案记录。只有分母可靠且各期可比时才能解释消长，缺期资料不能补零。
draw <- function(d, theme="rhythm", purpose="artistic", styled=TRUE, max_size=8.6) {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  a <- d
  stopifnot(!anyDuplicated(a[c("year","token")]),all(a$total>0),all(a$hits>=0))
  a$rate <- a$hits/a$total*10000
  if (!identical(sort(unique(as.numeric(a$year))),seq(1900,2010,10)) || any(a$total!=10000) || any(a$rate>100))
    stop("请先根据新表调整时间刻度、面积范围和图注。")
  a$word <- factor(a$token,levels=rev(unique(a$token)))
  if (!styled) return(ggplot(a,aes(year,rate,colour=word))+geom_line()+labs(x="年份",y="每万词"))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  colors <- grDevices::colorRampPalette(pal[c(5,2,4,1,6,3)],space="Lab")(nlevels(a$word))
  end <- a[a$year==max(a$year),]
  ggplot(a,aes(year,word,colour=word))+
    geom_point(data=a[a$rate==0,],shape=3,size=2.15,stroke=.65)+
    geom_point(data=a[a$rate>0,],aes(size=rate),shape=16,alpha=.96)+
    geom_text(data=end,aes(label=rate),x=2022,fontface="bold",size=3.7)+
    scale_colour_manual(values=colors,guide="none")+
    scale_x_continuous(breaks=c(seq(1900,2010,10),2022),labels=c(seq(1900,2010,10),"末期值"),
                       limits=c(1894,2029),expand=c(0,0),position="top")+
    scale_y_discrete(expand=expansion(add=.56))+
    scale_size_area(max_size=max_size,limits=c(0,100),breaks=c(10,50,100),name="每万词")+
    guides(size=guide_legend(override.aes=list(colour=ink)))+
    labs(x=NULL,y=NULL,title="词  随  时  变",subtitle="1900 – 2010     /     每十年一个样本，圆的面积表示词频",
         caption="自拟历时序列  /  每期一万词。十字表示该期零次，右侧为 2010 年的精确值。")+
    s+theme(panel.grid.major.x=element_blank(),legend.key.width=grid::unit(32,"pt"),
            legend.key.height=grid::unit(28,"pt"),axis.text.x=element_text(size=8.5),
            axis.text.y=element_text(size=10.5,colour=ink),plot.title=element_text(colour=pal[5]))
}
