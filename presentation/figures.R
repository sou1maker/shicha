# Run from the repository root through build.cjs. Base R only.
source("scripts/match_codebench.R", encoding="UTF-8")
source("presentation/charts.R", encoding="UTF-8")
source("presentation/cover.R", encoding="UTF-8")
args <- commandArgs(trailingOnly=TRUE)
stopifnot(length(args)==1L)
hourglass(args[1])
tab <- function(name) read.csv(file.path("results/codebench_timing", paste0(name,".csv")))
scores <- subset(tab("score_models"),sample=="shared" &
                 model %in% c("unadjusted","assignment","assignment_bins"))
scores <- scores[match(c("unadjusted","assignment","assignment_bins"),scores$model),]
groups <- subset(tab("group_summary"),sample=="shared")
groups <- groups[match(c("concentrated","dispersed"),groups$group),]
checks <- subset(tab("paired_checks"),design=="direct" & restriction=="all")
cut <- tab("timing_cutoffs")
pairs <- read.csv("results/codebench_supplement/timing_group_pairs.csv")
students <- do.call(rbind,lapply(paste0("data/codebench_",c("2017_1","2017_2","2018_1","2018_2"),".csv"),
                                read_codebench))
pairset <- subset(pairs,semester=="2017-1" & pair_id %in% c("P0014","P0061"))
pairset <- pairset[match(c("P0014","P0061"),pairset$pair_id),]
fetch <- function(assn, student) {
  k <- paste(students$assignment_key, students$student_key)
  i <- match(paste(assn,student), k)
  stopifnot(!anyNA(i))
  students[i,]
}
early <- fetch(pairset$assignment_key,pairset$low_student)
late <- fetch(pairset$assignment_key,pairset$high_student)
other <- fetch("2017-1/C02/A018",late$student_key[1])
both <- intersect(students$student_key[students$timing_group=="concentrated"],
                  students$student_key[students$timing_group=="dispersed"])
stopifnot(nrow(students)==10086L, length(both)==385L, nrow(scores)==3L,
          all(scores$records==sum(groups$records)), all(scores$assignments==161),
          identical(groups$median_bins,c(8L,36L)) || all(groups$median_bins==c(8,36)),
          all(late$active_bins==20 & early$active_bins==20),
          all(late$late_bins==20 & early$late_bins==1 & early$active_days>=2),
          all(abs(late$grade-early$grade-pairset$grade_gap)<1e-7),
          length(unique(c(late$student_key, early$student_key)))==4L,
          other$active_bins==20,other$late_bins==0,other$active_days==2L,
          other$timing_group=="dispersed", nrow(pairs)==checks$pairs,
          median(pairs$high_active_bins)==19,median(pairs$low_active_bins)==19,
          all(pairs$high_group=="concentrated" & pairs$low_group=="dispersed"),
          all(pmax(pairs$high_active_bins,pairs$low_active_bins) <=
              1.2*pmin(pairs$high_active_bins,pairs$low_active_bins)+1e-8),
          checks$lower_count+checks$tied+checks$higher==checks$pairs,
          checks$both_full<=checks$tied, abs(mean(pairs$grade_gap)-checks$estimate)<1e-8,
          nrow(cut)==5,all(cut$lower<0 & cut$upper>0),all(cut$pairs>0),
          all(cut$estimate<0),scores$lower[3]<0,scores$upper[3]>0,
          abs(cut$estimate[1]-checks$estimate)<1e-8,
          identical(as.numeric(round(scores$estimate,2)),c(-.73,-.65,-.20)))

# R generates the Office chart parts, scales, legends, labels and bin diagrams.
# The Node wrapper only packages these and sets the presentation typography.
ink <- "142F34"; muted <- "496469"; faint <- "B8C9C9"; white <- "FFFFFF"
teal <- "00776F"; coral <- "C74721"; grey <- "DBE6E6"; brand <- "F6F9F8"
orange <- "DD5025"; ocean <- "00867C"
minus <- function(x) sub("^-","−",x)
number <- function(x) format(x,big.mark=",",trim=TRUE,scientific=FALSE)
delta <- function(x) minus(sprintf("%+.2f",x))
gap <- function(x) sprintf("%.2f",abs(x))
ci <- function(row) paste0("[",delta(row$lower),", ",delta(row$upper),"] 分")
percent <- function(x) sprintf("%.0f%%",x*100)
slide <- function(heading, caption="", section="", style="正文") {
  pages[[length(pages)+1L]] <<- list(title=heading,caption=caption,section=section,
                                     style=style,objects=list())
}
obj <- function(kind, name, x, y, w, h, ...) {
  stopifnot(x >=0, y >=0, w>=0, h>=0, x+w<=960.001, y+h<=540.001)
  page <- length(pages)
  n <- length(pages[[page]]$objects)+1L
  pages[[page]]$objects[[n]] <<- list(kind=kind,name=name,x=x,y=y,w=w,h=h,...)
}
txt <- function(label, x,y,w,h,size=19,col=ink, bold=FALSE, align="left", font="sans", name=label) {
  obj("text",name,x,y,w,h,label=label,size=size,col=col,bold=bold,align=align,font=font)
}
rule <- function(name, x,y,w,h,col=faint,lwd=.85) obj("rule",name,x,y,w,h,col=col,lwd=lwd)
scale_x <- function(x,w,limits) function(v) x+w*(v-limits[1])/diff(limits)
axis_labels <- function(x,y,w,range,values,labels) {
  pos <- scale_x(x,w,range)
  rule("分数坐标轴",x,y,w,0)
  for(i in seq_along(values)) {
    px <- pos(values[i])
    rule(paste("刻度",i),px,y,0,5)
    txt(labels[i],px-22,y+6,44,24,15,muted,FALSE,"center","num",paste("刻度值",labels[i]))
  }
}
bands <- function(row, row_colour, y, label, desc, last=FALSE) {
  # Equal-size cells denote counts, not chronological timestamps.
  x <- 265; w <- 461; gap <- 4; bins <- row$active_bins[1]
  filled <- row$late_bins[1]
  txt(label,56,y-8,177,33,21,row_colour,TRUE)
  txt(desc,56,y+24,184,31,15,muted)
  size <- (w-(bins-1)*gap)/bins
  obj("bins",paste0(label,"的活跃时段"),x,y,w,47,count=bins,filled=filled,gap=gap,
      col=row_colour,base=if (last) "CDDEDB" else grey)
  txt(percent(filled/bins),735,y-15,167,73,48,row_colour,TRUE,"right","num")
}
pages <- list()
slide("作业时差",section="研究问题", style="封面")
obj("cover","时差沙漏",460,0,500,540)
txt("编程作业集中在最后一天写，",66,287,430,43,25,ink)
txt("得分会更低吗？",66,330,390,43,25,ink)

slide("同样有 20 个活跃时段，谁得分更高？",
      "每 5 分钟内有过编辑，就记一个活跃时段。两份作业满分都是 10 分。")
x0 <- 189; width <- 640; limits <- c(0,10)
X <- scale_x(x0,width,limits)
yc <- c(231,370)
lst <- list()
for (i in 1:2) {
  task <- c("作业甲","作业乙")[i]
  txt(task,56,yc[i]-22,109,44,22,ink,TRUE)
  lst <- c(lst,list(seg(paste0(task,"满分刻度"),limits,rep(3-i,2),"DFE8E8",1.3)))
  lst <- c(lst,list(seg(paste0(task,"组间分差"),c(late$grade[i],early$grade[i]),
                        rep(3-i,2),"839C9D",3)))
}
lst <- c(lst,list(dot("集中组",late$grade,2:1,orange,17),
                  dot("分散组",early$grade,2:1,ocean,17)))
xy_chart("同等活跃时段下两对学生的作业得分",x0-32,161.5,width+64,278,
         c(-.5,10.5),c(.5,2.5),lst)
for (i in 1:2) {
  for (j in 1:2) {
    value <- c(late$grade[i],early$grade[i])[j]
    label <- paste(c("集中组","分散组")[j],sprintf("%.2f",value))
    txt(label,X(value)-78,yc[i]-59,156,41,21,c(coral,teal)[j],TRUE,"center")
  }
}
axis_labels(x0,439,width,limits,seq(0,10,2),as.character(seq(0,10,2)))

slide("怎么区分集中编辑和分散编辑？",
      "每格是一个活跃时段。彩色格表示截止前 24 小时内的编辑。")
txt("开场两对学生的安排",56,154,190,27,15,muted)
txt("最后 24 小时占比",715,154,185,27,15,muted,FALSE,"right")
bands(late,coral,212,"集中组","占比至少 80%")
bands(early,teal,326,"分散组","至多 50%，至少两天有编辑")
txt(paste0("从 CodeBench 选取四个学期的 ",number(nrow(students))," 条学生作业记录。"),
    56,427,850,38,18,ink)

slide("为什么不能直接比均分？",
      paste0("两组都出现的 ",scores$assignments[1]," 份作业，共 ",number(scores$records[1]),
             " 条学生作业记录。"),section="比较思路")
txt("活跃时段数的中位数",212,150,590,33,16,muted)
x0 <- 212; width <- 620; maxval <- 40
bar_chart("活跃时段数中位数",x0,189,width,244,c("分散组","集中组"),
          rev(groups$median_bins),c(ocean,orange),maxval,115L)
for(i in 1:2) {
  y <- c(250,372)[i]; val <- groups$median_bins[i]
  txt(c("集中组","分散组")[i],56,y-34,142,39,23,c(coral,teal)[i],TRUE)
  txt(paste0(number(groups$records[i])," 条记录"),56,y+6,149,28,15,muted)
  txt(as.character(val),x0+width*val/maxval+16,y-38,90,73,47,c(coral,teal)[i],TRUE,"left","num")
}
axis_labels(x0,438,width,c(0,maxval),seq(0,40,10),as.character(seq(0,40,10)))

slide("怎样把编辑量和时间安排分开？",
      "用多元线性回归，让每份作业有自己的基准分。",style="模型")
obj("math","多元线性回归方程",66,157,828,103)
# Each label connects directly to its own term in the equation.
for(i in 1:5) {
  at <- c(222,349,478,617,749)[i]
  rule(paste("公式标引",i),at,253,0,27,if(i==3)coral else "98AFAC",1.1)
  txt(c("作业得分","作业基准分","组别","活跃时段数","随机误差")[i],
      at-64,285,128,42,18,if(i==3)coral else muted,i==3,"center")
}
txt("集中组记为 1，分散组记为 0",155,329,650,33,17,muted,FALSE,"center")
txt("作业和编辑量相同时，β 表示两组的平均分差。",41,405,878,52,22,ink,TRUE,"center")

slide(paste0("两组的得分差距从 ",gap(scores$estimate[1])," 分缩小到 ",gap(scores$estimate[3])," 分"),
      paste0("同一批 ",number(scores$records[1])," 条记录中，控制作业和编辑量后，分差的 95% 置信区间为 ",
             ci(scores[3,]),"。"),section="初步观察")
interval_plot <- function(data, x, y, w, h, limits, ticks, highlight, names, colours) {
  n <- nrow(data)
  yy <- rev(seq_len(n))
  zero <- seg("零分差",c(0,0),c(.51,n+.49),"7D9699",1.15,TRUE)
  layers <- list(zero)
  for(i in seq_len(n)) {
    layers <- c(layers,list(seg(paste(names[i],"95% 区间"),
                              c(data$lower[i],data$upper[i]),rep(yy[i],2L),
                              colours[i],if(i==highlight) 4.3 else 2.9)))
  }
  for(k in list(which(seq_len(n)!=highlight),highlight)) {
    layers <- c(layers,list(dot(if(length(k)==1L) "重点估计" else "对照估计",
                              data$estimate[k],yy[k],if(length(k)==1L) colours[k] else muted,
                              if(length(k)==1L) 15 else 11)))
  }
  xy_chart("集中组减分散组的分差及 95% 置信区间",x,y,w,h,limits,c(.5,n+.5),layers)
  axis_labels(x,y+h,w,limits,ticks,ifelse(abs(ticks)<1e-6,"0",minus(sprintf("%+.1f",ticks))))
}
nm <- c("直接比较均分","控制作业差异","再控制编辑量")
interval_plot(scores,255,181,486,248,c(-1.25,.40),c(-1.2,-.9,-.6,-.3,0,.3),
              3,nm,c("91A8AB","91A8AB",teal))
txt("集中组减分散组",56,139,185,32,15,muted)
txt("横线为 95% 置信区间",255,139,460,32,15,muted)
txt("分差（分）",748,139,151,32,15,muted,FALSE,"right")
for(i in 1:3) {
  y <- 181+(i-.5)*248/3
  txt(nm[i],56,y-23,198,46,20,if(i==3)teal else ink,i==3)
  txt(delta(scores$estimate[i]),744,y-28,155,56,34,if(i==3)teal else ink,TRUE,"right","num")
}

slide(paste0("按编辑量配对后，集中组平均低 ",gap(checks$estimate)," 分"),
      "同一份作业中，两组各取一人。较多一方的活跃时段数最多为另一方的 1.2 倍。")
txt(paste(checks$pairs,"对"),55,148,217,75,48,ink,TRUE)
txt("配对后，两组的活跃时段数中位数均为 19。",267,171,627,43,18,muted)
g <- c(checks$lower_count,checks$tied,checks$higher)
catnames <- c("分散组更高","同分","集中组更高")
bar_chart("配对后的分数高低",56,245,844,109,catnames,g,c(teal,"E1EBE9",coral),
          sum(g),0L,stacked=TRUE)
centres <- 56+844*(cumsum(g)-g/2)/sum(g)
for(i in 1:3) {
  c1 <- if (i==2) ink else white
  txt(paste0(g[i]," 对"),centres[i]-92,254,184,51,30,c1,TRUE,"center")
  txt(catnames[i],centres[i]-88,302,176,37,18,c1,FALSE,"center")
}
txt(paste0("其中 ",checks$both_full," 对双方均满分"),centres[2]-165,357,330,35,16,muted,FALSE,"center")
txt("近一半的配对中，两人得分相同。",56,413,470,50,21,ink,TRUE)
txt(paste0("平均分差的 95% 置信区间为 ",ci(checks)),
    466,415,434,46,18,muted,FALSE,"right")

slide(paste0("五种分组下，集中组平均低 ",gap(max(cut$estimate))," 至 ",gap(min(cut$estimate))," 分"),
      "每次调整一个门槛，重新配对。五种分组下的 95% 置信区间都跨过零。")
a <- c(56,186,313)
for(i in 1:3) txt(c("集中组下限","分散组上限","配对数")[i],a[i],139,c(110,110,82)[i],31,15,muted,FALSE,"center")
txt("集中组减分散组（分）",426,139,468,31,15,muted,FALSE,"center")
for(i in 1:5) {
  y <- 175+(i-.5)*52
  vals <- c(percent(cut$concentrated_min[i]),percent(cut$dispersed_max[i]),as.character(cut$pairs[i]))
  for(j in 1:3) txt(vals[j],a[j],y-21,c(110,110,82)[j],42,21,if(i==1)teal else ink,
                    i==1,"center","num")
}
interval_plot(cut,426,175,466,260,c(-.8,.6),seq(-.8,.6,by=.2),1L,
              paste(percent(cut$concentrated_min),percent(cut$dispersed_max)),
              c(teal,rep("91A8AB",4)))

slide("编辑量相近时，还看不出哪组得分更高",
      paste0("回归估计集中组低 ",gap(scores$estimate[3])," 分，配对后平均低 ",gap(checks$estimate),
             " 分。两个 95% 置信区间都跨过零。"),section="初步判断与下一步",style="追问")
txt("开场得 5 分的同学，做两份作业时各有 20 个活跃时段。",56,147,660,33,17,ink)
txt("最后 24 小时占比",714,148,185,31,15,muted,FALSE,"right")
bands(late,coral,212,"作业甲","集中在最后一天",TRUE)
bands(other,teal,312,"另一份作业","分两天提前编辑",TRUE)
txt("如果让同一个人和自己比，结果会怎样？",55,405,855,54,24,ink,TRUE)

# Base R serializer, using UTF-8 regardless of the Windows console code page.
as_json <- function(x) {
  if (is.list(x)) {
    parts <- vapply(x, as_json, character(1), USE.NAMES=FALSE)
    if (is.null(names(x))) return(paste0("[",paste(parts,collapse=","),"]"))
    fields <- paste0(encodeString(names(x),quote='"'),":",parts)
    return(paste0("{",paste(fields,collapse=","),"}"))
  }
  stopifnot(length(x)==1L,!is.na(x))
  if (is.logical(x)) return(if(x) "true" else "false")
  if (is.numeric(x)) return(num(x))
  encodeString(enc2utf8(x),quote='"')
}
cat(enc2utf8(as_json(pages)))
