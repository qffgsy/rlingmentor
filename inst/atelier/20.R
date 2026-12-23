# 20  词与中心词相隔多远？  /  依存跨度弧图
# 父节点为零的根不画边。每条弧使用 sin 生成半波，横坐标两端严格等于原始词位。
# 弧线只编码跨度，不给出依存方向与关系。查看方向请回到原有 tree 任务。
draw <- function(d, theme="midnight", purpose="presentation", styled=TRUE) {
  # 普通图和设计稿取自同一份教学数据。修改图形后请复核标题里的样例数值。
  z <- run_task("dependency",d)
  a <- d
  a$head_id <- as.integer(a$head_id)
  a$sent <- paste("句",a$sent_id)
  v <- a[a$head_id!=0,]
  v$span <- abs(v$head_id-v$token_id)
  if (!styled) return(ggplot(v,aes(factor(span)))+geom_bar()+labs(x="相隔词位",y="依存边数"))
  s <- ling_theme(theme=theme, purpose=purpose)
  pal <- ling_palette(theme)
  ink <- s$text$colour
  bg <- s$plot.background$fill
  soft <- function(x, k=.25) grDevices::colorRampPalette(c(bg,x))(101)[round(100*k)+1L]
  arcs <- do.call(rbind,lapply(seq_len(nrow(v)),function(i) {
    q <- v[i,]
    t <- seq(0,1,length.out=81)
    data.frame(edge=i,sent=q$sent,x=q$token_id*(1-t)+q$head_id*t,
               y=.23+sin(pi*t)*q$span*.62,span=q$span)
  }))
  roots <- a[a$head_id==0,]
  ggplot()+
    geom_path(data=arcs,aes(x,y,group=edge,alpha=span),linewidth=.66,colour=pal[1])+
    geom_point(data=a,aes(token_id,.23),colour=pal[1],size=1.5)+
    geom_text(data=a[a$head_id!=0,],aes(token_id,-.24,label=token),colour=ink,size=3.8)+
    geom_label(data=roots,aes(token_id,-.24,label=token),colour=bg,fill=pal[2],
               fontface="bold",size=3.55,linewidth=0,label.padding=grid::unit(.18,"lines"))+
    facet_wrap(~sent,ncol=2)+scale_alpha_continuous(range=c(.46,1),guide="none")+
    coord_cartesian(xlim=c(.28,7.72),ylim=c(-.82,3.03),expand=FALSE)+
    labs(x=NULL,y=NULL,title="词与中心词相隔多远？",subtitle="弧连接一对依存词，跨得越远，弧越高。实底词是句子的根。",
         caption=sprintf("自拟例句  /  %d 条依存边。保留原顺序与统一词位间距，方向和关系见原表。",nrow(v)))+
    s+theme(axis.text=element_blank(),panel.grid.major.x=element_blank(),panel.grid.major.y=element_blank(),
            strip.text=element_text(hjust=0,colour=pal[2]))
}
