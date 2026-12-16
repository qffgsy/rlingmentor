# Run manually at the project root to regenerate ONLY the synthetic graphics fixtures.
local({
  set.seed(2036)
  emit <- function(nm, d) {
    for (folder in c("inst/extdata","examples"))
      write.csv(d, file.path(folder,paste0(nm, ".csv")), row.names=FALSE,
                na="",fileEncoding="UTF-8",quote=TRUE)
  }
  period <- rep(c(2016:2019,2021:2025),each=6)
  size <- sample(1750:3700,length(period))
  emit("periods",data.frame(doc_id=sprintf("T%02d",seq_along(period)),period=period,
      hits=rbinom(length(period),size,0.008 + .00155*(period-2016)),total=size))
  f <- expand.grid(time_norm=seq(0,1,.1),item_id=sprintf("I%d",1:3),
                   condition=c("Rising","Falling"), speaker_id=sprintf("S%02d",1:8),
                   stringsAsFactors=FALSE)
  ix <- as.integer(factor(f$speaker_id))
  f$F0 <- round(152+ix*5 + ifelse(f$condition=="Rising",57*f$time_norm^2,
                    47-61*f$time_norm) + rnorm(nrow(f),0,4),1)
  emit("pitch",f)
  x <- expand.grid(item_id=sprintf("W%02d",1:6),condition=c("Short","Long"),
                   speaker_id=sprintf("S%02d",1:8),stringsAsFactors=FALSE)
  x$duration_ms <- round(135+as.integer(factor(x$speaker_id))*4 +
      44*(x$condition=="Long")+rnorm(nrow(x),0,17),1)
  emit("durations",x)
  emit("variants",data.frame(group=c("A","B","C","D","E"),
      hits=c(2,11,18,26,33),total=c(25,30,31,38,40)))
  emit("regions",data.frame(region=paste0("Site ",LETTERS[1:9]),
       lon=c(112,114,117,112.6,115.4,117.8,113,115.8,116),
       lat=c(29.2,29,29.2,31,31.4,31.1,33,33.2,32.7),
       speakers=c(27,28,31,26,36,32,29,36,3),hits=c(5,11,17,13,22,26,18,30,1),
       total=c(27,28,31,26,36,32,29,36,3)))
  L <- expand.grid(respondent_id=sprintf("P%02d",1:45),
                   item=c("Clarity","Confidence","Interest","Workload"),
                   stringsAsFactors=FALSE)
  L$response <- pmax(1L,pmin(5L,round(rnorm(nrow(L),c(4,3.3,4.2,2.4)[match(L$item,
        unique(L$item))],1.1))))
  L$response[c(4,60,92,151,156)] <- NA_integer_
  emit("likert",L)
  parse <- function(sent,w,h,r) data.frame(doc_id="S",sent_id=sent,
      token_id=seq_along(h), token=strsplit(w," ",fixed=TRUE)[[1]],head_id=h,
      relation=strsplit(r," ",fixed=TRUE)[[1]])
  emit("syntax",rbind(
    parse("01","学生 在 课堂 上 讨论 语法",c(5,3,5,3,0,5),"nsubj case obl case root obj"),
    parse("02","我们 昨天 读 了 两 本 书",c(3,3,0,3,6,7,3),"nsubj advmod root aux nummod clf obj"),
    parse("03","她 认真 地 写作",c(4,4,2,0),"nsubj advmod mark root"),
    parse("04","老师 今天 讲解 新 的 例句",c(3,3,0,6,4,3),"nsubj advmod root amod mark obj")))
  g <- rep(c("Reports","Stories","Dialogue"),each=5)
  props <- rbind(c(38,8,6,3,18,8), c(17,29,8,13,8,16), c(9,14,35,16,4,7))
  Z <- t(vapply(seq_along(g),function(i)
      as.numeric(rmultinom(1,sample(120:215,1),props[match(g[i],unique(g)),])),numeric(6)))
  colnames(Z) <- c("Noun","Verb","Pronoun","Adverb","Number","Adjective")
  emit("features",data.frame(doc_id=sprintf("D%02d",seq_along(g)),group=g,Z))
  d <- expand.grid(practice=0:6,course=c("A","B"),id=1:4,stringsAsFactors=FALSE)
  d$score <- round(55+2*d$practice+4*(d$course=="B")+1.5*d$practice*(d$course=="B")+
                   rnorm(nrow(d),0,5),1)
  d$id <- sprintf("P%02d",seq_len(nrow(d)))
  emit("regression",d)
  m <- lm(score~course*practice,d)
  ci <- confint(m)
  emit("estimates",data.frame(term=c("Intercept","B vs A","Practice","Interaction"),
       estimate=unname(coef(m)),lower=unname(ci[,1]),upper=unname(ci[,2]),level=.95,
       scale="Score points",reference="A at practice 0"))
  grid <- expand.grid(practice=0:6,course=c("A","B"),stringsAsFactors=FALSE)
  ci <- predict(m,grid,interval="confidence")
  emit("predictions",data.frame(group=grid$course,x=grid$practice,estimate=ci[,1],
       lower=ci[,2],upper=ci[,3],level=.95,scale="Mean score"))
  # Variable-length bags of tokens, for distribution examples only.
  lex <- strsplit("之 一 人 有 为 也 以 不 而 所 在 于 中 书 学 言 行 水 天 山 君 其 年 读 日 见 可 生 时 来 事 家 闻 大 心 友 语 小 后 美 同 看 问 道 城 东 先 文 国 明 月 西 去 新 子 风 雨 长 安 至"," ")[[1]]
  bags <- lapply(1:30,function(j) {
    n <- sample(105:179,1)
    prob <- 1/(seq_along(lex)^if(j<=15) .84 else 1.15)
    words <- sample(lex,n,replace=TRUE,prob=prob)
    data.frame(doc_id=sprintf("C%02d",j),sent_id=ceiling(seq_len(n)/10),
      token_id=(seq_len(n)-1) %% 10+1,token=words,group=if(j<=15)"A" else "B")
  })
  emit("corpus",do.call(rbind,bags))
})
