# No optional testing package is required.
if (!exists("ling_tasks", mode = "function")) library(rlingmentor)
close_to <- function(a,b) isTRUE(all.equal(a,b,check.attributes=FALSE,tolerance=1e-10))
reject <- function(expr) inherits(try(force(expr), silent=TRUE),"try-error")
d <- ling_example()
x <- d$token[3]
stopifnot(nrow(d)==34, d$doc_id[1]=="001",d$sent_id[1]=="01",
          identical(as_token_table(ling_example("sentences"))$token, d$token),
          reject(check_tokens(rbind(d,d[1,]))),reject(ling_example("../tokens")),
          reject(check_tokens(transform(d,group=seq_len(nrow(d))))),
          reject(check_tokens(transform(d,token_id=1.5))),
          reject(read_ling_csv("not.a.file.csv")))
path <- tempfile(fileext=".csv")
writeLines(c("doc_id,token,score","001,NA,2","010,,4"),path)
csv <- read_ling_csv(path)
stopifnot(csv$doc_id[1]=="001",csv$token[1]=="NA",is.na(csv$token[2]),csv$score[2]==4)
writeLines(c("x,x","1,2"),path)
stopifnot(reject(read_ling_csv(path)))
writeLines(c("score","Inf"),path)
stopifnot(reject(read_ling_csv(path)))
unlink(path)

f <- frequency_rank(d)
stopifnot(nrow(f)==16, sum(f$n)==34, all(f$N[f$group=="A"]==14),
          all(f$rank[f$group=="B"]==1), nrow(frequency_rank(d,top=1))==11,
          all(frequency_rank(d,by_group=FALSE,exclude=x)$N==34),
          nrow(frequency_rank(d,min_n=99))==0, reject(frequency_rank(d,scale=0)),
          all(target_frequency(d,"absent")$n==0),
          close_to(target_frequency(d,x,1000)$rate,c(4/14,2/20)*1000),
          close_to(sum(pos_distribution(d)$proportion),2),
          close_to(document_dispersion(d,x)$coverage,.75),
          close_to(document_dispersion(d,x)$DP,13/51),
          is.na(document_dispersion(d,"absent")$DP))
k <- kwic_table(d,x,0)
stopifnot(nrow(k)==6,all(k$left==""),all(k$right==""),!nrow(kwic_table(d,"absent")),
          reject(kwic_table(d,x,-1)),reject(collocations(d,x,0)))
# Sentences with ambiguous concatenated keys and non-consecutive token IDs.
s <- data.frame(doc_id=c("a.b","a.b","a","a","a"),sent_id=c("c","c","b.c","b.c","b.c"),
                token_id=c(10,12,4,5,7),token=c("u","x","y","x","y"),group="A")
k <- kwic_table(s,"x",20)
stopifnot(identical(k$left,c("u","y")),identical(k$right,c("","y")))
co <- collocations(s,"x",1)
cy <- co[co$token=="y",]
stopifnot(cy$n==2,cy$left==1,cy$right==1,cy$slots==6,cy$node_slots==3,
          cy$context_slots==2,cy$MI==1,close_to(cy$logDice,14+log2(4/5)),
          sum(collocations(s,"x",1,"left")$n)==2,
          sum(collocations(s,"x",1,"right")$n)==1,
          nrow(collocations(s,"x",1,min_n=2))==1,
          !nrow(collocations(s,"absent")), !nrow(collocations(s[1,],"u")),
          !nrow(ngram_rank(s,4)), sum(ngram_rank(s,2)$n)==3,
          sum(ngram_rank(d,2)$n)==nrow(d)-8)
# Cross-check directional slots and moving type counts against brute force.
set.seed(27)
for (n in c(1,2,4,13,35,121)) {
  v <- sample(letters[1:4],n,replace=TRUE)
  z <- data.frame(doc_id="1",sent_id=ceiling(seq_len(n)/7),token_id=seq_len(n),token=v,group="A")
  for (w in c(1,2,5,10)) {
    for (dir in c("left","right","both")) {
      off <- outer(seq_len(n),seq_len(n),function(i,j) j-i)
      valid <- abs(off)>0 & abs(off)<=w & outer(z$sent_id,z$sent_id,"==")
      if (dir=="left") valid <- valid & off<0
      if (dir=="right") valid <- valid & off>0
      ix <- which(valid & (v=="a"),arr.ind=TRUE)
      actual <- collocations(z,"a",w,dir)
      stopifnot(sum(actual$n)==nrow(ix), all(actual$slots==sum(valid)))
      for(j in seq_len(nrow(actual))) {
        hit <- actual$token[j]
        stopifnot(actual$n[j]==sum(v[ix[,2]]==hit),
                  actual$context_slots[j]==sum(valid[,v==hit,drop=FALSE]))
      }
    }
    slow <- if (n>=w) mean(vapply(seq_len(n-w+1),function(i)
      length(unique(v[i:(i+w-1)]))/w, numeric(1))) else NA_real_
    stopifnot(close_to(lexical_diversity(z,w)$MATTR,slow))
  }
}
a <- keywords(d,"A","B",test="fisher")
b <- keywords(d,"B","A",test="fisher")
b <- b[match(a$token,b$token),]
stopifnot(close_to(a$log_ratio,-b$log_ratio),close_to(a$signed_G2,-b$signed_G2),
          close_to(a$p,b$p),close_to(a$p_adj,p.adjust(a$p,"BH")), all(is.finite(a$log_ratio)),
          close_to(a$p[a$token==x],fisher.test(matrix(c(4,10,2,18),2))$p.value),
          close_to(a$signed_G2[a$token==x],2*sum(c(4,10,2,18)*log(c(4,10,2,18)*34/c(84,392,120,560)))),
          reject(keywords(d,"A","A")),reject(keywords(d,"A","C")),
          !nrow(keywords(d,"A","B",min_n=80)),reject(keywords(d,"A","B",smooth=0)))
filtered <- keywords(d,"A","B",min_n=4,test="fisher")
stopifnot(close_to(filtered$p_adj,a$p_adj[match(filtered$token,a$token)]),
          all(filtered$family_size==14),keywords(transform(d,token="x"),"A","B")$p==1)
doc <- document_keyness(d,"A","B")
stopifnot(all(doc$method=="exact"),all(doc$permutations==6),
          close_to(doc$delta[doc$token==x],((2/6+2/8)/2-1/12)*10000),
          all(doc$p>=2/6), all(doc$p<=1),
          reject(document_keyness(d[d$doc_id!="001",],"A","B")))
state <- .Random.seed
random <- document_keyness(d,"A","B",permutations=5)
stopifnot(identical(state,.Random.seed), all(random$p>=1/6),
          identical(random,document_keyness(d,"A","B",permutations=5)))
an <- ling_example("annotation")
r <- reverse_lookup(an,"NOUN","VERB",window=2)
stopifnot(nrow(r)==3, r$left[2]==an$token[7], r$right[2]==an$token[9],
          nrow(reverse_lookup(an,construction="N_to_V",min_confidence=.9))==1,
          !nrow(reverse_lookup(an,token="absent",window=1)),
          reject(reverse_lookup(an,min_confidence=2)),
          all(abs(with(transition_table(an),tapply(proportion,base,sum))-1)<1e-10))
align <- align_annotations(an,an[nrow(an):2,])
zz <- annotation_agreement(align)
stopifnot(zz$summary$kappa==1,nrow(zz$missing)==1,
          reject(align_annotations(an,transform(an,token="wrong"))))
ratings <- ling_example("ratings")
aa <- annotation_agreement(ratings,c("Lin","Wu"))
stopifnot(aa$summary$paired==12,aa$summary$missing==1,close_to(aa$summary$observed,10/12),
          close_to(aa$summary$kappa,23/31),sum(aa$confusion$n)==12,nrow(aa$disagreements)==2,
          reject(annotation_agreement(ratings)),reject(nominal_alpha(rbind(ratings,ratings[1,]))))
constant <- data.frame(unit_id=c(1,1,2,2),rater=c("x","y"),label="same")
stopifnot(is.na(annotation_agreement(constant)$summary$kappa),
          is.na(nominal_alpha(constant)$alpha),
          is.na(nominal_alpha(transform(constant,label=NA))$alpha),
          annotation_agreement(constant[c(1,4),])$summary$status=="no_pairs")
simple <- transform(constant,label=c("a","a","a","b"))
stopifnot(close_to(nominal_alpha(simple)$alpha,0),
          close_to(nominal_alpha(ratings)$alpha,1-(6/38)/(1-sum(c(16,13,9)*c(15,12,8))/(38*37))))
scores <- ling_example("prepost")
p <- prepost_analysis(scores)
test <- t.test(scores$post[1:8], scores$pre[1:8], paired=TRUE)
stopifnot(identical(p$summary$mean_change,c(6,2.25)),p$contrast$difference==3.75,
          nrow(p$excluded)==2, nrow(p$pairs)==16, close_to(p$summary$p_t[1],test$p.value),
          close_to(p$summary$ci_low[1],test$conf.int[1]),
          close_to(p$summary$dz[1],6/sd(p$pairs$change[1:8])),
          reject(prepost_analysis(rbind(scores,scores[1,]))))
long <- rbind(data.frame(scores[1:2],time="post",score=scores$post),
              data.frame(scores[1:2],time="pre",score=scores$pre))
stopifnot(close_to(prepost_analysis(long[sample(nrow(long)),])$summary,p$summary),
          reject(prepost_analysis(rbind(long,long[1,]))),
          is.na(prepost_analysis(scores[1,])$summary$p_t),
          is.na(prepost_analysis(transform(scores,post=pre))$summary$dz[1]),
          prepost_analysis(transform(scores,post=NA))$summary$paired[1]==0)
v <- normalize_vowels(ling_example("vowels"))
stopifnot(all(abs(tapply(v$F1z,v$speaker_id,mean))<1e-10),
          all(abs(tapply(v$F2z,v$speaker_id,sd)-1)<1e-10),
          reject(normalize_vowels(v[1:2,])))
tr <- ling_example("trials")
m <- rt_summary(tr)
stopifnot(m$audit$total==96,m$audit$retained==86,sum(m$by_participant$n_trials)==86,
          !nrow(rt_summary(tr,1,2)$by_participant),reject(rt_summary(tr,2000,100)))
plotting <- requireNamespace("ggplot2",quietly=TRUE)
for (id in ling_tasks()$task) {
  res <- run_task(id,with_plot=plotting)
  stopifnot(is.data.frame(res$table),nrow(res$table)>0,identical(res$table,res$tables[[1]]))
  if (plotting && !id %in% c("kwic","import")) {
    stopifnot(inherits(res$plot,"ggplot"))
    invisible(ggplot2::ggplot_build(res$plot))
  }
}
stopifnot(reject(run_task("unknown")),reject(run_task("rank",bogus=1)))
if (plotting && requireNamespace("shiny",quietly=TRUE))
  stopifnot(inherits(ling_workbench(),"shiny.appobj"))
message("All task, numerical, validation and boundary checks passed.")
