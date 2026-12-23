# 22  一格就是一份回答  /  单位方格图
# 按题项排序后以整除和取余求行列，单元格数量严格等于原始行数。每题 45 格，横向九格。
# 格子已按等级排序，不能跨面板按位置对齐学生。高分含义依赖题目措辞。
draw <- function(d, theme="geometry", purpose="presentation", styled=TRUE, ncol=9) {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  a <- d
  a$response <- as.integer(a$response)
  stopifnot(ncol>=3,ncol==floor(ncol),all(is.na(a$response) | a$response %in% 1:5))
  if (!styled) return(ggplot(a,aes(item,fill=factor(response)))+geom_bar()+labs(x=NULL,y="回答数"))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  a <- a[order(a$item,a$response,na.last=TRUE),]
  a$rank <- ave(seq_len(nrow(a)),a$item,FUN=seq_along)-1
  a$x <- a$rank%%ncol
  a$y <- -floor(a$rank/ncol)
  a$txt <- ifelse(is.na(a$response),"–",as.character(a$response))
  a$paper <- c(pal[2],soft(pal[2],.35),soft(ink,.11),soft(pal[1],.37),pal[1])[a$response]
  a$paper[is.na(a$paper)] <- bg
  a$letter <- ifelse(a$response %in% c(1,5),bg,ink)
  a$item <- factor(a$item,levels=c("Clarity","Confidence","Interest","Workload"),
                   labels=c("清晰度","信心","兴趣","工作量"))
  ggplot(a,aes(x,y))+
    geom_tile(aes(fill=paper),colour=soft(ink,.19),width=.92,height=.91,linewidth=.24)+
    geom_text(aes(label=txt,colour=letter),size=3.2,fontface="bold")+
    scale_fill_identity()+scale_colour_identity()+
    facet_wrap(~item,ncol=2)+
    scale_x_continuous(expand=expansion(add=.52))+scale_y_continuous(expand=expansion(add=.52))+
    labs(title="四个问题，四种回答分布",x=NULL,y=NULL,
         subtitle="每格一份回答，每题按等级从左到右排列。短横线表示未回答。",
         caption=sprintf("模拟问卷  /  每题 45 格，共 %d 个空缺。面板间同一格不对应同一人。",sum(is.na(a$response))))+
    s+theme(panel.border=element_blank(),panel.grid.major.x=element_blank(),panel.grid.major.y=element_blank(),
            axis.text=element_blank(),axis.ticks=element_blank(),strip.text=element_text(size=10.5))
}
