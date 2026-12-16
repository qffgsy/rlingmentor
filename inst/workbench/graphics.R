# Keep UI controls declarative. Names are also the arguments saved in replay scripts.
graphics_fields <- function(id,d) {
  k <- function(name,label,items,default=NULL) pick(paste0("g_",name),label,items,default)
  b <- function(name,label,yes=TRUE) checkboxInput(paste0("g_",name),label,yes)
  n <- function(name,label,value,min=1,max=100,step=1)
    numericInput(paste0("g_",name),label,value,min,max,step=step)
  txt <- function(name,label,value) textInput(paste0("g_",name),label,value)
  goal <- function() txt("target","目标词","之")
  lim <- function(l=15,m=60) n("limit","最多显示",l,1,m)
  freq <- function() n("min_n","最低次数",1,1,1e7)
  seed <- function() n("seed","随机种子",42,0,2147483647)
  level <- function() k("level","置信水平",c("90%"=.9,"95%"=.95,"99%"=.99),.95)
  unit <- function() k("scale","频率单位",c("每千词"=1000,"每万词"=10000,"每百万词"=1000000),10000)
  win <- function() n("window","每侧窗口（词）",2)
  norm <- function() b("normalized","按说话人标准化 F1 和 F2",FALSE)
  lab <- function() b("labels","显示标签")
  basis <- function() tagList(b("relative","把计数转为篇内比例"),b("standardize","按特征列标准化"))
  choice <- function(items) k("view","查看",items)
  switch(id,
    zipf=tagList(b("by_group","按组分别排名"),freq()),
    cloud=tagList(lim(35,120),freq(),seed()),
    positions=tagList(goal(),b("relative","按篇长换算相对位置")),
    concordance=tagList(goal(),n("window","左右各取几词",3,0,100),lim(12,40)),
    register=tagList(goal(),unit(),level()),
    trend=tagList(n("step","相邻时期间隔",1,1,10000),unit(),level(),
      n("reps","每期重抽样次数",1000,100,20000,100),seed()),
    network=tagList(b("focus","指定中心词"),conditionalPanel("input.g_focus",goal()),
                    win(),freq(),n("limit","最多显示的节点数",12,2,35),seed()),
    colloc_dot=tagList(goal(),win(),freq(),lim()),
    pos_dot=note("每组各类合计为 100%。"),
    matrix=k("fill_by","热图填色",c("常类内行比例"="proportion","原始次数"="n")),
    flow=if("confidence" %in% names(d())) tagList(b("cut","筛选置信度",FALSE),
      conditionalPanel("input.g_cut",sliderInput("g_min_confidence","最低置信度",0,1,.8,step=.05)))
      else note("按词位统计常类和语境词类。"),
    vowel_summary=tagList(norm(),level()),
    f0=tagList(k("unit","纵轴单位",c("赫兹"="Hz","半音"="semitones")),
         conditionalPanel("input.g_unit == 'semitones'",n("reference","参考频率（Hz）",100,.01,10000,.1)),
         choice(c("按说话人"="speaker","按发音项"="items","均值与逐点区间"="mean")),
         conditionalPanel("input.g_view == 'mean'",level())),
    duration=,accuracy=,variants=level(),
    rt_dist=tagList(sliderInput("g_range","保留范围（毫秒）",100,3000,c(200,2000),step=50),
                    b("log_axis","对数横轴",FALSE),n("bins","分箱数",16,4,100)),
    likert=tagList(n("points","量表级数",5,3,9),k("mode","画法",c("发散堆叠"="diverging","普通堆叠"="stacked"))),
    tree={
      x <- d()
      req(!is.null(x))
      validate(need(all(c("doc_id","sent_id") %in% names(x)),"需要 doc_id、sent_id"))
      u <- unique(x[c("doc_id","sent_id")])
      k("sentence","选择句子",stats::setNames(seq_len(nrow(u)),paste(u$doc_id,u$sent_id,sep=" / ")))
    },
    dependency=choice(c("关系类型"="relation","依存长度"="length","方向"="direction")),
    forest=k("ratio","效应尺度",c("读取 null 列，缺省为差值"="auto","差值，参考线为 0"="no","比值，参考线为 1"="yes")),
    predictions=b("continuous","横轴为连续数值"),
    diagnostics={
      columns <- names(d())
      tagList(k("response","数值因变量",columns,if("score" %in% columns)"score" else columns[1]),
       k("predictor","数值预测变量",columns,if("practice" %in% columns)"practice" else columns[2]),
       k("group","交互分组",c("无"="",columns),if("course" %in% columns)"course" else ""),
       choice(c("残差与拟合值"="residuals","正态 Q–Q 图"="qq","杠杆与影响"="leverage")))
    },
    map=tagList(n("min_speakers","最少说话人数",5,5,1e7),lab(),
      note("使用 WGS84 地区中心。原表与模板只在本机处理。自备合规底图可在 R 中传入 sf 对象。")),
    pca=tagList(choice(c("文档得分"="scores","特征载荷"="loadings","解释比例"="scree")),basis(),lab()),
    ca=tagList(choice(c("双标图"="both","文档坐标"="documents","特征坐标"="features","惯量比例"="scree")),lab()),
    cluster=tagList(choice(c("聚类树"="tree","按树排序的热图"="heatmap")),
         n("k","簇数",3,2,1500),
         k("method","连接方法",c("Ward 平方法"="ward.D2","最长距离"="complete",
                             "平均距离"="average","最短距离"="single")),basis()))
}
graphics_args <- function(id,input,d) {
  prep <- get(paste0(".make_",id),envir=environment(run_task),inherits=FALSE)
  opts <- as.list(formals(prep))[-1L]
  for (nm in names(opts)) {
    if(nm=="style") next
    if (id=="rt_dist" && nm %in% c("lower","upper")) {
      opts[[nm]] <- req(input$g_range)[if(nm=="lower") 1 else 2]
      next
    }
    if (id=="network" && nm=="target" && identical(input$g_focus,FALSE)) {
      opts[nm] <- list(NULL)
      next
    }
    if (id=="flow") {
      if ("confidence" %in% names(d()) && isTRUE(input$g_cut)) opts[[nm]] <- req(input$g_min_confidence)
      next
    }
    v <- input[[paste0("g_",nm)]]
    req(!is.null(v))
    if(id=="forest" && nm=="ratio") {
      opts[nm] <- list(if(v=="auto") NULL else v=="yes")
      next
    }
    if(id=="diagnostics" && nm=="group" && !nzchar(v)) {
      opts[nm] <- list(NULL)
      next
    }
    opts[[nm]] <- if (is.numeric(opts[[nm]])) as.numeric(v) else v
  }
  opts
}
