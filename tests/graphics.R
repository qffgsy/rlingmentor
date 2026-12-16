# Independent numerical checks, including missingness and design boundaries.
if (!exists("ling_tasks",mode="function")) library(rlingmentor)
near <- function(a,b) isTRUE(all.equal(a,b,tolerance=1e-9,check.attributes=FALSE))
bad <- function(expr) inherits(try(force(expr),silent=TRUE),"try-error")
d <- ling_example()
a <- ling_example("annotation")
t <- ling_tasks()
stopifnot(nrow(t)==43,length(unique(t$task))==43,length(unique(t$example))==20)
for (i in seq_len(nrow(t))) {
  task <- t$task[i]
  z <- run_task(task)
  stopifnot(identical(z$tables[[1L]],z$table),is.null(z$plot),
            all(vapply(z$tables,is.data.frame,logical(1))))
  replay <- do.call(run_task,c(list(task=task,d=ling_example(t$example[i])),z$parameters))
  stopifnot(identical(z$table,replay$table))
}
stopifnot(nrow(run_task("matrix")$table)==12,sum(run_task("matrix")$table$n)==5,
          sum(transition_table(a)$n)==13,bad(run_task("vowel",style="arbitrary")))
tok <- d$token[3]
f <- run_task("positions",target=tok)
stopifnot(nrow(f$table)==6,nrow(f$tables$documents)==4,
          all(f$table$fraction>0 & f$table$fraction<1),
          !nrow(run_task("positions",target="missing")$table))
c3 <- run_task("concordance",target=tok,limit=3)
stopifnot(nrow(c3$table)==6,nrow(c3$tables$shown)==3)
zip <- run_task("zipf",d)
stopifnot(sum(zip$table$types)==16,all(zip$table$rank>0),
   sum(zip$table$n*zip$table$types)==34,nrow(zip$table)==3)
set.seed(72)
before <- .Random.seed
nw <- run_task("network",window=1)
nw2 <- run_task("network",window=1,seed=1234)
stopifnot(identical(.Random.seed,before),
          identical(nw$table[1:3],nw2$table[1:3]),
          !identical(nw$tables$nodes$x,nw2$tables$nodes$x),
          !any(nw$table$from==nw$table$to))
adj <- which(utils::head(d$doc_id,-1)==utils::tail(d$doc_id,-1) &
              utils::head(d$sent_id,-1)==utils::tail(d$sent_id,-1))
for(i in seq_len(nrow(nw$table))) {
  v <- nw$table[i,]
  obs <- sum((d$token[adj]==v$from & d$token[adj+1]==v$to) |
             (d$token[adj]==v$to & d$token[adj+1]==v$from))
  stopifnot(v$weight==obs)
}
stopifnot(bad(run_task("network",d,target="absent")),bad(run_task("trend",reps=1)))
tr <- run_task("trend",reps=200)
stopifnot(identical(.Random.seed,before),length(unique(tr$table$segment))==2,
          near(tr$table$estimated,as.vector(tapply(tr$tables$documents$rate,tr$tables$documents$period,mean))),
          all(tr$table$n==6))
one <- ling_example("periods")[c(1,7),]
stopifnot(all(is.na(run_task("trend",one)$table$lower)))
flow <- run_task("flow",min_confidence=.9)
stopifnot(sum(flow$table$n)==flow$tables$audit$retained,
     all(flow$table$a1-flow$table$a0==flow$table$n),
     all(flow$table$b1-flow$table$b0==flow$table$n))
pitch <- ling_example("pitch")
pitch$F0 <- as.numeric(pitch$F0)
pitch$F0[1:3] <- c(0,NA,200)
p0 <- run_task("f0",pitch,unit="semitones",reference=100)
stopifnot(p0$tables$audit$unvoiced==2,any(abs(p0$tables$measurements$value-12)<1e-10),
          bad(run_task("f0",rbind(pitch,pitch[1,]))),bad(run_task("f0",reference=0)))
vs <- run_task("vowel_summary",normalized=TRUE)
stopifnot(all(vs$table$speakers==8),nrow(vs$tables$speakers)==24)
rt <- run_task("rt_dist")
stopifnot(rt$tables$audit$total==96,nrow(rt$table)==86,
          run_task("accuracy")$table$total[1]==48,all(run_task("duration")$table$n==8))
v <- data.frame(group=letters[1:4],hits=c(0,8,20,14),total=20)
wc <- run_task("variants",v)$table
for(i in 1:nrow(v)) {
  ci <- suppressWarnings(stats::prop.test(v$hits[i],20,correct=FALSE)$conf.int)
  stopifnot(near(ci,c(wc$lower[i],wc$upper[i])))
}
stopifnot(bad(run_task("variants",transform(v,hits=999))))
l <- run_task("likert")$table
stopifnot(all(abs(tapply(l$proportion,l$item,sum)-1)<1e-10),sum(l$n)==175,
          sum(l$missing[!duplicated(l$item)])==5,bad(run_task("likert",points=3)))
syn <- ling_example("syntax")
cyclic <- syn[1:6,]
cyclic$head_id[1:2] <- c(2,1)
stopifnot(bad(run_task("tree",cyclic)),bad(run_task("tree",sentence=10)),
          sum(run_task("dependency")$table$n)==nrow(syn)-4,
          nrow(run_task("tree",sentence=2)$table)==7)
geo <- run_task("map")
stopifnot(nrow(geo$table)==8,geo$tables$audit$suppressed==1,
          !"Site I" %in% geo$table$region,bad(run_task("map",min_speakers=2)),
          bad(run_task("map",transform(ling_example("regions"),speaker_id="XX"))))
reg <- ling_example("regression")
model <- stats::lm(score~course*practice,data=reg)
est <- model_intervals(model,"A")
stopifnot(near(est$estimate,as.numeric(stats::coef(model))),
          near(est$lower,stats::confint(model)[,1]),
          near(est$estimate,as.numeric(ling_example("estimates")$estimate)),
          near(run_task("diagnostics")$table$fitted,as.numeric(stats::fitted(model))))
nd <- reg[1:4,]
b <- prediction_intervals(model,nd,"practice","course")
stopifnot(near(b$upper,stats::predict(model,newdata=nd,interval="confidence")[,3]),
          bad(run_task("forest",ratio=TRUE)))
m <- stats::glm(am~mpg,data=mtcars,family=stats::binomial())
stopifnot(all(model_intervals(m,"zero mpg",exponentiate=TRUE)$lower>0),
          all(prediction_intervals(m,mtcars,"mpg")$lower>=0))
wide <- document_features(d)
stopifnot(sum(as.matrix(wide[-(1:2)]))==34)
raw <- ling_example("features")
x <- as.matrix(raw[-(1:2)])
y <- x/rowSums(x)
pca <- run_task("pca")
ref <- stats::prcomp(y,scale.=TRUE)
stopifnot(near(pca$tables$variance$share,ref$sdev^2/sum(ref$sdev^2)))
ca <- run_task("ca")
chi <- suppressWarnings(stats::chisq.test(x,correct=FALSE))
stopifnot(near(sum(ca$tables$inertia$inertia),as.numeric(chi$statistic)/sum(x)),
          bad(run_task("ca",transform(raw,Noun=-1))))
h <- stats::hclust(stats::dist(scale(y)),method="ward.D2")
cl <- run_task("cluster")
stopifnot(identical(cl$table$doc_id,raw$doc_id[h$order]),
          all(cl$table$cluster==stats::cutree(h,3)[h$order]),
          nrow(cl$tables$segments)==3*(nrow(raw)-1),bad(run_task("cluster",k=18)))
stopifnot(identical(run_task("rank",metric="n")$table,run_task("rank",metric="rate")$table),
          bad(run_task("rank",metric="other")))
message("All 43 task defaults and independent numerical checks passed.")
