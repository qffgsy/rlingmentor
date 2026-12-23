# 19  “之”与“书”在哪一格相遇？  /  原序词位矩阵
# 用 doc_id 和 sent_id 生成句键。横向直接用 token_id，避免把不同文档的同号句并为一行。
# 相同词位不等于语法对齐。空白没有被计为一个词，跨行不能直接判定搭配。
draw <- function(d, theme="midnight", purpose="presentation", styled=TRUE, target="书", other="之") {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  check_tokens(d)
  stopifnot(target!=other)
  a <- d
  a$key <- paste(a$doc_id,a$sent_id,sep="  /  ")
  a$row <- factor(a$key,levels=rev(unique(a$key)))
  a$role <- ifelse(a$token==target,"target",ifelse(a$token==other,"other","rest"))
  if (!styled) return(ggplot(a,aes(token_id,row,label=token))+geom_text()+labs(x="句内词位",y="句子"))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  f <- c(target=pal[2],other=bg,rest=soft(ink,.09))
  border <- c(target=pal[2],other=pal[1],rest=soft(ink,.17))
  a$paper <- unname(f[a$role]); a$line <- unname(border[a$role])
  a$letter <- ifelse(a$role=="target",bg,ifelse(a$role=="other",pal[1],ink))
  a$bold <- ifelse(a$role=="rest","plain","bold")
  ggplot(a,aes(token_id,row))+
    geom_tile(aes(fill=paper,colour=line),width=.91,height=.85,linewidth=.42)+
    geom_text(aes(label=token,colour=letter,fontface=bold),size=4.6)+
    scale_fill_identity()+scale_colour_identity()+
    scale_x_continuous(breaks=seq_len(max(a$token_id)),position="top",expand=expansion(add=.52))+
    scale_y_discrete(expand=expansion(add=.56))+
    labs(title=sprintf("把“%s”和“%s”放回原句",target,other),subtitle="按文档号与句号分行，从左到右读词位。每格对应原表中的一个词。",
         x=NULL,y=NULL,caption=sprintf("自拟例句  /  实底“%s”共 %d 次，描边“%s”共 %d 次。空白表示句子已结束。",target,sum(a$role=="target"),other,sum(a$role=="other")))+
    s+theme(panel.grid.major.x=element_blank(),panel.grid.major.y=element_blank(),
            plot.title=element_text(colour=pal[2]))
}
