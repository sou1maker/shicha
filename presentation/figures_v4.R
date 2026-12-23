# Run from repository root via presentation/build_v4.cjs. Base R only.
# 13 crisp, zero-fluff slides with REAL population charts over 10,086 / 3,537 records.
# ZERO animations, ZERO transitions, ZERO notes, ZERO parentheses clutter, 1 link on Slide 1.
# Unified sign across ALL results: concentrated minus dispersed.
# Unit-paired bold numbers (8 次, 36 次, 299 对, 100%) use Microsoft YaHei (matching user edit);
# pure decimals/ticks/English use Times New Roman; equation & β use Cambria Math.
source("scripts/match_codebench.R", encoding = "UTF-8")
source("scripts/fit_codebench.R", encoding = "UTF-8")
source("presentation/charts_v4.R", encoding = "UTF-8")
source("presentation/cover.R", encoding = "UTF-8")

args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
hourglass(args[1])

# Strict global typography tokens
H3 <- 18
BODY <- 15
CAP <- 13
STAT <- 44
VAL <- 24

tab <- function(name) read.csv(file.path("results/codebench_timing", paste0(name, ".csv")))
scores <- subset(tab("score_models"), sample == "shared" &
                   model %in% c("unadjusted", "assignment", "assignment_bins"))
scores <- scores[match(c("unadjusted", "assignment", "assignment_bins"), scores$model), ]
groups <- subset(tab("group_summary"), sample == "shared")
groups <- groups[match(c("concentrated", "dispersed"), groups$group), ]
groups_all <- subset(tab("group_summary"), sample == "input")
checks <- subset(tab("paired_checks"), design == "direct" & restriction == "all")
cut <- tab("timing_cutoffs")
students <- do.call(rbind, lapply(
  paste0("data/codebench_", c("2017_1", "2017_2", "2018_1", "2018_2"), ".csv"),
  read_codebench
))

# Shared 3,537 records (161 assignments containing both groups)
cd <- subset(students, timing_group != "other")
cd$conc <- as.integer(cd$timing_group == "concentrated")
both_assign <- ave(cd$conc, cd$assignment_key, FUN = function(x) diff(range(x)))
sh <- cd[both_assign == 1, ]
n_all <- nrow(students)
n_classes <- length(unique(paste(students$semester, students$class_id, sep = "/")))
n_assign <- length(unique(students$assignment_key))
n_students <- length(unique(students$student_key))
n_shared <- nrow(sh)
n_conc_all <- groups_all$records[groups_all$group == "concentrated"]
n_disp_all <- groups_all$records[groups_all$group == "dispersed"]
n_other_all <- groups_all$records[groups_all$group == "other"]
n_conc_sh <- sum(sh$conc == 1L)
n_disp_sh <- sum(sh$conc == 0L)

# Real semester counts for Slide 2
sems <- c("2017-1", "2017-2", "2018-1", "2018-2")
sem_n <- as.integer(table(students$semester)[sems])

# Real grade distribution for Slide 5 (shared 3,537)
g_breaks <- c(-0.01, 4.99, 7.99, 9.99, 10.01)
g_labs <- c("低于 5 分", "5 至 7.9 分", "8 至 9.9 分", "满分 10 分")
gc_pct <- as.numeric(100 * table(cut(sh$grade[sh$conc == 1L], g_breaks)) / n_conc_sh)
gd_pct <- as.numeric(100 * table(cut(sh$grade[sh$conc == 0L], g_breaks)) / n_disp_sh)

# Real active_bins quartiles for Slide 6 (shared 3,537)
qc <- as.numeric(quantile(sh$active_bins[sh$conc == 1L], probs = c(0.25, 0.50, 0.75)))
qd <- as.numeric(quantile(sh$active_bins[sh$conc == 0L], probs = c(0.25, 0.50, 0.75)))

# Real binned effort vs mean grade for Slide 7 (shared 3,537)
b_breaks <- c(1, 5, 10, 20, 40, Inf)
b_labs <- c("2–5 次", "6–10 次", "11–20 次", "21–40 次", "41 次以上")
sh$eb <- cut(sh$active_bins, breaks = b_breaks, labels = b_labs)
bc_mean <- vapply(b_labs, function(b) mean(sh$grade[sh$eb == b & sh$conc == 1L]), numeric(1))
bd_mean <- vapply(b_labs, function(b) mean(sh$grade[sh$eb == b & sh$conc == 0L]), numeric(1))
bc_n <- vapply(b_labs, function(b) sum(sh$eb == b & sh$conc == 1L), integer(1))
bd_n <- vapply(b_labs, function(b) sum(sh$eb == b & sh$conc == 0L), integer(1))

# Within-student analysis (unified sign: concentrated minus dispersed)
both_keys <- intersect(unique(cd$student_key[cd$conc == 1L]),
                       unique(cd$student_key[cd$conc == 0L]))
ws_data <- cd[cd$student_key %in% both_keys, ]
stopifnot(length(both_keys) == 385L, nrow(ws_data) == 2791L)
nc <- ave(ws_data$conc, ws_data$student_key, FUN = sum)
nd <- ave(1L - ws_data$conc, ws_data$student_key, FUN = sum)
w_bal <- ifelse(ws_data$conc == 1L, 0.5 / nc, 0.5 / nd)
ws_fit <- function(formula, label) {
  fit <- lm(formula, data = ws_data, weights = w_bal, na.action = na.fail)
  X <- model.matrix(fit)
  j <- match("conc", colnames(X))
  sw <- sqrt(w_bal)
  Xw <- X * sw
  z <- lm.fit(Xw[, -j, drop = FALSE], Xw[, j])$residuals
  inf <- matrix(z * (residuals(fit) * sw) / sum(z^2), ncol = 1L)
  v <- cluster_meat(inf, ws_data$student_key) +
    cluster_meat(inf, ws_data$assignment_key) - crossprod(inf)
  df <- min(length(unique(ws_data$student_key)),
            length(unique(ws_data$assignment_key))) - 1L
  iv <- wald_interval(unname(coef(fit)[j]), drop(v), df)
  data.frame(model = label, estimate = iv[["estimate"]],
             std_error = iv[["std_error"]], lower = iv[["lower"]],
             upper = iv[["upper"]], p_value = iv[["p_value"]],
             stringsAsFactors = FALSE)
}
ws_scores <- rbind(
  ws_fit(grade ~ conc + student_key, "直接比个人均分"),
  ws_fit(grade ~ conc + student_key + assignment_key, "控制作业差异"),
  ws_fit(grade ~ conc + student_key + assignment_key + active_bins, "再控制活跃时段")
)

ws_pairs <- do.call(rbind, lapply(split(ws_data, ws_data$student_key), function(g) {
  ci_idx <- which(g$conc == 1L); di_idx <- which(g$conc == 0L)
  cand <- expand.grid(c = ci_idx, d = di_idx)
  cand$ratio <- pmax(g$active_bins[cand$c], g$active_bins[cand$d]) /
    pmin(g$active_bins[cand$c], g$active_bins[cand$d])
  cand <- cand[cand$ratio <= 1.20 + 1e-12, , drop = FALSE]
  if (!nrow(cand)) return(NULL)
  cand$gap <- g$late_share[cand$c] - g$late_share[cand$d]
  cand <- cand[order(cand$ratio, -round(cand$gap, 12L),
                     g$assignment_id[cand$c], g$assignment_id[cand$d]), ]
  b <- cand[1L, ]
  data.frame(c_assn = g$assignment_key[b$c], d_assn = g$assignment_key[b$d],
             c_bins = g$active_bins[b$c], d_bins = g$active_bins[b$d],
             c_grade = g$grade[b$c], d_grade = g$grade[b$d],
             diff = g$grade[b$c] - g$grade[b$d])
}))
ws_disp_hi <- sum(ws_pairs$diff < 0)
ws_tied <- sum(ws_pairs$diff == 0)
ws_conc_hi <- sum(ws_pairs$diff > 0)
ws_both_full <- sum(ws_pairs$c_grade == 10 & ws_pairs$d_grade == 10)
ws_mean <- mean(ws_pairs$diff)
ws_e <- ws_pairs$diff - ws_mean
ws_M <- length(ws_e)
share_a <- outer(ws_pairs$c_assn, ws_pairs$c_assn, "==") |
  outer(ws_pairs$c_assn, ws_pairs$d_assn, "==") |
  outer(ws_pairs$d_assn, ws_pairs$c_assn, "==") |
  outer(ws_pairs$d_assn, ws_pairs$d_assn, "==")
ws_se <- sqrt(sum((ws_e %*% t(ws_e)) * share_a) / ws_M^2)
ws_lo <- ws_mean + qt(0.025, ws_M - 1L) * ws_se
ws_hi <- ws_mean + qt(0.975, ws_M - 1L) * ws_se

# Also compute low-effort exclusion check (active_bins >= 6) in R
sh6 <- sh[sh$active_bins >= 6L, ]
ba6 <- ave(sh6$conc, sh6$assignment_key, FUN = function(x) diff(range(x)))
sh6 <- sh6[ba6 == 1, ]
fit6 <- lm(grade ~ conc + assignment_key + active_bins, sh6, na.action = na.fail, x = TRUE)
j6 <- match("conc", colnames(fit6$x))
z6 <- lm.fit(fit6$x[, -j6, drop = FALSE], fit6$x[, j6])$residuals
est6 <- unname(coef(fit6)[j6])
inf6 <- matrix(z6 * residuals(fit6) / sum(z6^2), ncol = 1L)
v6 <- cluster_meat(inf6, sh6$student_key) + cluster_meat(inf6, sh6$assignment_key) - crossprod(inf6)
df6 <- min(length(unique(sh6$student_key)), length(unique(sh6$assignment_key))) - 1L
iv6 <- wald_interval(est6, drop(v6), df6)
low_conc_pct <- 100 * mean(sh$active_bins[sh$conc == 1L] <= 5L)

stopifnot(n_all == 10086L, n_shared == 3537L, n_conc_sh == 658L, n_disp_sh == 2879L,
          sum(sem_n) == n_all, all(qc == c(3, 8, 20)), all(qd == c(21, 36, 54)),
          ws_M == 175L, ws_disp_hi == 55L, ws_tied == 86L, ws_conc_hi == 34L,
          ws_both_full == 85L, checks$pairs == 299L,
          scores$lower[3] < 0, scores$upper[3] > 0,
          ws_scores$lower[3] < 0, ws_scores$upper[3] > 0,
          ws_lo < 0, ws_hi > 0, iv6[["lower"]] < 0, iv6[["upper"]] > 0)

# Palette
ink <- "142F34"; muted <- "496469"; faint <- "B8C9C9"; white <- "FFFFFF"
teal <- "00776F"; coral <- "C74721"; grey <- "DBE6E6"; soft <- "EBF2F0"
orange <- "DD5025"; ocean <- "00867C"

minus <- function(x) sub("^-", "−", x)
number <- function(x) format(x, big.mark = ",", trim = TRUE, scientific = FALSE)
delta <- function(x) minus(sprintf("%+.2f", x))
gap <- function(x) sprintf("%.2f", abs(x))
pct1 <- function(a, b) sprintf("%.1f%%", 100 * a / b)
range_txt <- function(lo, hi) paste0(delta(lo), " 至 ", delta(hi), " 分")

pages <- list()
slide <- function(heading, caption = "", section = "", style = "正文") {
  pages[[length(pages) + 1L]] <<- list(
    title = heading, caption = caption, section = section, style = style, objects = list()
  )
}
obj <- function(kind, name, x, y, w, h, ...) {
  stopifnot(x >= 0, y >= 0, w >= 0, h >= 0, x + w <= 960.001, y + h <= 540.001)
  page <- length(pages)
  n <- length(pages[[page]]$objects) + 1L
  pages[[page]]$objects[[n]] <<- list(kind = kind, name = name, x = x, y = y, w = w, h = h, ...)
}
# font: "sans" (mixed YaHei+TNR), "zh" (pure Microsoft YaHei, e.g. "8 次"), "num" (pure Times New Roman)
txt <- function(label, x, y, w, h, size = BODY, col = ink, bold = FALSE,
                align = "left", font = "sans", name = label, valign = "middle", wrap = FALSE, url = NULL) {
  obj("text", name, x, y, w, h, label = label, size = size, col = col,
      bold = bold, align = align, font = font, valign = valign, wrap = wrap, url = url)
}
rect_box <- function(name, x, y, w, h, fill, line_col = NULL, lwd = 0.8) {
  obj("rect", name, x, y, w, h, fill = fill, line_col = line_col, lwd = lwd)
}
rule <- function(name, x, y, w, h, col = faint, lwd = .85, dash = FALSE) {
  obj("rule", name, x, y, w, h, col = col, lwd = lwd, dash = dash)
}
dot_shape <- function(name, cx, cy, r, fill) {
  obj("circle", name, cx - r, cy - r, 2 * r, 2 * r, fill = fill)
}
scale_x <- function(x, w, limits) function(v) x + w * (v - limits[1]) / diff(limits)
axis_labels <- function(x, y, w, range, values, labels) {
  pos <- scale_x(x, w, range)
  rule("分数坐标轴", x, y, w, 0)
  for (i in seq_along(values)) {
    px <- pos(values[i])
    rule(paste("刻度", i), px, y, 0, 5)
    txt(labels[i], px - 26, y + 6, 52, 22, CAP, muted, FALSE, "center", "num", paste("刻度值", labels[i]))
  }
}
interval_plot <- function(data, x, y, w, h, limits, ticks, highlight, names, colours) {
  n <- nrow(data)
  yy <- rev(seq_len(n))
  zero <- seg("零分差", c(0, 0), c(.52, n + .48), "7D9699", 1.2, TRUE)
  layers <- list(zero)
  for (i in seq_len(n)) {
    layers <- c(layers, list(seg(
      paste(names[i], "95% 区间"),
      c(data$lower[i], data$upper[i]), rep(yy[i], 2L),
      colours[i], if (i == highlight) 4.4 else 2.8
    )))
  }
  for (k in list(which(seq_len(n) != highlight), highlight)) {
    layers <- c(layers, list(dot(
      if (length(k) == 1L) "重点估计" else "对照估计",
      data$estimate[k], yy[k], if (length(k) == 1L) colours[k] else muted,
      if (length(k) == 1L) 15 else 11
    )))
  }
  xy_chart("集中组减分散组的分差及 95% 置信区间", x, y, w, h, limits, c(.5, n + .5), layers)
  axis_labels(x, y + h, w, limits, ticks, ifelse(abs(ticks) < 1e-6, "0", minus(sprintf("%+.1f", ticks))))
}

# ==============================================================================
# SLIDE 1: 封面（极简平衡 + 统一 13pt 底栏 + 唯一超链接）
# ==============================================================================
slide("投入差不多，\n时间安排会影响成绩吗？", section = "研究问题", style = "封面")
obj("cover", "时差沙漏", 476, 0, 484, 523)
txt("回归分析课程项目", 60, 126, 380, 26, 16, teal, TRUE, name = "课程标签")
txt("比较编辑量相近时，临期突击与分散写的成绩", 60, 316, 405, 28, BODY, muted, FALSE, name = "研究目的")
rule("封面分隔线", 60, 376, 56, 0, faint, 1.1)
txt("数据来源：", 60, 402, 74, 24, CAP, muted, FALSE, name = "来源前缀")
txt("CodeBench 1.81 公开数据集", 128, 402, 260, 24, CAP, teal, FALSE,
    name = "数据来源链接", url = "https://codebench.icomp.ufam.edu.br/dataset/")
txt("汇报人：高子帅", 60, 432, 340, 24, CAP, ink, FALSE, name = "汇报人")
txt("小组成员：刘如一  方泽锦  高子帅", 60, 460, 360, 24, CAP, muted, FALSE, name = "小组成员")

# ==============================================================================
# SLIDE 2: 原始数据与四学期规模（真实柱状图 + 3 类原始文件）
# ==============================================================================
slide("原始数据里有什么？",
      paste0("四个学期、", n_classes, " 个班、", n_assign, " 份作业、", number(n_students),
             " 名学生，共 ", number(n_all), " 条记录。"),
      section = "数据与编码")
raw_rows <- list(
  c("作业信息", coral, "开放与截止时间，只保留课后作业"),
  c("编辑日志", teal,  "每次改动代码的时间戳，按作业合并"),
  c("评分记录", ink,   "0 至 10 分总分，及对错和空白题数")
)
for (i in seq_along(raw_rows)) {
  yy <- 190 + (i - 1) * 76
  txt(raw_rows[[i]][1], 56, yy, 110, 28, H3, raw_rows[[i]][2], TRUE)
  txt(raw_rows[[i]][3], 172, yy, 300, 28, BODY, ink, FALSE)
  rule(paste0("原始分隔", i), 56, yy + 48, 396, 0, "E2EBEB", 0.9)
}
txt("没有现成的时间占比，也没有独立计时器记录总编辑分钟数。",
    56, 424, 410, 42, CAP, muted, FALSE, wrap = TRUE)

# Right side: real 4-semester sample size column chart
txt("四个学期有效记录数", 500, 152, 400, 24, CAP, muted, FALSE, "center")
sem_x <- 508; sem_w <- 384; sem_y <- 190; sem_h <- 220; sem_max <- 4800
col_chart("四学期记录数", sem_x, sem_y, sem_w, sem_h, sems,
          list(list(name = "记录数", values = sem_n, colour = c(ocean, "7BA6A2", ocean, "7BA6A2"))),
          sem_max, gap = 75L)
rule("学期底轴", sem_x, sem_y + sem_h, sem_w, 0, faint, 0.9)
for (i in 1:4) {
  cx <- sem_x + (i - 0.5) * sem_w / 4
  top_y <- sem_y + sem_h * (1 - sem_n[i] / sem_max)
  txt(number(sem_n[i]), cx - 44, top_y - 26, 88, 22, CAP, ink, TRUE, "center", "num")
  txt(sems[i], cx - 42, sem_y + sem_h + 8, 84, 22, CAP, muted, FALSE, "center", "num")
}

# ==============================================================================
# SLIDE 3: 数据清洗流程 + 首次定义「活跃时段」及近似编辑量
# ==============================================================================
slide("我们怎么清洗和处理数据？",
      "平台没有独立计时器，我们用 5 分钟「活跃时段数」近似衡量平台内编辑量。")

# Top compact 3-step cleaning funnel (exact R-verified counts)
fx <- c(56, 352, 648); fw <- 256; fy <- 146; fh <- 76
steps_data <- list(
  list("第 1 步  清洗原始日志", "10,086 条，403 份作业", "总分有效，至少 2 个活跃时段", "EDF4F2", ink),
  list("第 2 步  分出两组学生", "7,688 条进入两组候选",  "去掉中间 2,398 条记录",      "EDF4F2", ink),
  list("第 3 步  只留共有作业", "3,537 条，161 份作业",  "回归对比固定用这批数据",       "E1F0ED", teal)
)
for (i in 1:3) {
  st <- steps_data[[i]]
  rect_box(paste0("清洗步", i), fx[i], fy, fw, fh, st[[4]], if (i == 3) teal else "CBD8D6", if (i == 3) 1.1 else 0.7)
  txt(st[[1]], fx[i] + 14, fy + 8,  fw - 28, 20, 12, if (i == 3) teal else muted, TRUE, "left", "zh")
  txt(st[[2]], fx[i] + 14, fy + 29, fw - 28, 24, 15, st[[5]], TRUE, "left", "zh")
  txt(st[[3]], fx[i] + 14, fy + 53, fw - 28, 18, 11.5, muted, FALSE, "left", "zh")
  if (i < 3) txt("›", fx[i] + fw + 6, fy + 22, 28, 32, 24, muted, TRUE, "center", "num")
}

# Bottom compact 6-window visual defining 活跃时段 on first appearance
txt("示意：30 分钟窗口，改过代码记 1 格，连改多次仍 1 格",
    56, 250, 490, 22, CAP, muted)
wx0 <- 56; ww <- 132; wgap <- 10; wy <- 300; wh <- 68
win_meta <- list(
  list("19:00–19:05", "改 1 次",   teal,  white, c(0.45),                    "记 1 格"),
  list("19:05–19:10", "连改 6 次", teal,  white, c(0.18,0.32,0.44,0.58,0.70,0.82), "仍记 1 格"),
  list("19:10–19:15", "没改代码",  soft,  muted, numeric(0),                 "不计"),
  list("19:15–19:20", "没改代码",  soft,  muted, numeric(0),                 "不计"),
  list("19:20–19:25", "改 2 次",   coral, white, c(0.32, 0.68),              "最后一天 1 格"),
  list("19:25–19:30", "改 4 次",   coral, white, c(0.22,0.42,0.62,0.82),     "最后一天 1 格")
)
for (i in 1:6) {
  m <- win_meta[[i]]
  bx <- wx0 + (i - 1) * (ww + wgap)
  rect_box(paste0("时间格", i), bx, wy, ww, wh, m[[3]])
  txt(m[[1]], bx, wy - 19, ww, 18, 11, muted, FALSE, "center", "num")
  txt(m[[2]], bx, wy + 8,  ww, 22, 12.5, m[[4]], TRUE, "center", "zh")
  if (length(m[[5]]) > 0) {
    for (k in seq_along(m[[5]])) {
      dot_shape(paste0("编辑点", i, "_", k), bx + ww * m[[5]][k], wy + 46, 3.8, white)
    }
  } else {
    rule(paste0("空窗短线", i), bx + 42, wy + 46, 48, 0, "B8C9C9", 1.1)
  }
  txt(m[[6]], bx, wy + wh + 6, ww, 20, 12, if (i <= 2) teal else if (i >= 5) coral else muted,
      i != 3 && i != 4, "center", "zh")
}
rule("临期分界线", wx0 + 4 * (ww + wgap) - wgap / 2, wy - 20, 0, wh + 46, coral, 1.2, dash = TRUE)
txt("截止前 24 小时", wx0 + 4 * (ww + wgap) - 58, wy - 39, 120, 18, 12, coral, TRUE, "center")

rule("指标底线", 56, 412, 848, 0, faint, 0.85)
txt("活跃时段数：上图共 4 格，全库 2 至 315 次", 56, 428, 320, 24, CAP, ink, TRUE, "left", "zh")
txt("最后 24 小时占比：右侧 2 格 ÷ 4 格 = 50%", 392, 428, 290, 24, CAP, ink, TRUE, "left", "zh")
txt("编辑天数：亮格横跨的自然日数", 698, 428, 208, 24, CAP, ink, TRUE, "right", "zh")
txt("注意：活跃时段数只是编辑量的近似替代，不等于真实学习分钟数。", 56, 456, 848, 22, CAP, muted)

# ==============================================================================
# SLIDE 4: 怎么区分集中组和分散组？（写明举 20 格例子 + 首次交代全部 10,086 占比）
# ==============================================================================
slide("怎么区分集中组和分散组？",
      "按最后 24 小时占比划分，下面举两位各有 20 个活跃时段的学生为例。")

rx <- 250; rw <- 500; rgap <- 4
rect_box("格图例早", rx, 156, 14, 14, "D6E4E2")
txt("更早日子里的活跃时段", rx + 22, 151, 180, 24, CAP, muted, FALSE, "left", "zh")
rect_box("格图例橙", rx + 206, 156, 14, 14, coral)
rect_box("格图例青", rx + 224, 156, 14, 14, teal)
txt("最后 24 小时内的活跃时段", rx + 246, 151, 210, 24, CAP, ink, TRUE, "left", "zh")

txt("集中组", 56, 198, 170, 28, H3, coral, TRUE)
txt("最后 24 小时占比 ≥ 80%", 56, 226, 188, 24, CAP, muted)
obj("bins", "集中组二十格", rx, 196, rw, 44, count = 20L, filled = 20L, gap = rgap, col = coral, base = grey)
txt("100%", 766, 186, 134, 64, STAT, coral, TRUE, "right", "zh")

txt("分散组", 56, 288, 170, 28, H3, teal, TRUE)
txt("≤ 50% 且至少 2 天写过", 56, 316, 188, 24, CAP, muted)
obj("bins", "分散组二十格", rx, 286, rw, 44, count = 20L, filled = 1L, gap = rgap, col = teal, base = "D6E4E2")
txt("5%", 766, 276, 134, 64, STAT, teal, TRUE, "right", "zh")

txt("全部 10,086 条记录的分组构成，仅在此处说明", 56, 376, 420, 24, CAP, muted)
comp_v <- c(n_conc_all, n_other_all, n_disp_all)
bar_chart("全部记录分组占比", 56, 404, 844, 48, c("集中组", "中间状态", "分散组"),
          comp_v, c(coral, "DCE5E4", ocean), n_all, 0L, stacked = TRUE)
cc <- 56 + 844 * (cumsum(comp_v) - comp_v / 2) / n_all
txt("集中组 689 条，6.8%", 56, 456, 200, 22, CAP, coral, TRUE, "left", "zh")
txt("中间 2,398 条，23.8%", cc[2] - 96, 417, 192, 22, CAP, ink, FALSE, "center", "zh")
txt("分散组 6,999 条，69.4%", cc[3] - 120, 417, 240, 22, CAP, white, TRUE, "center", "zh")
txt("中间状态不进入两组对比", 650, 456, 250, 22, CAP, muted, FALSE, "right")

# ==============================================================================
# SLIDE 5: 真实成绩分布（首次说明共有 161 份作业 3,537 条）
# ==============================================================================
slide("不控制编辑量时，集中组均分低 0.73 分",
      paste0("共有作业 ", length(unique(sh$assignment_key)), " 份、共 ",
             number(n_shared), " 条，超过六成拿了满分 10 分。"),
      section = "不同学生对比")

gx <- 108; gw <- 744; gy <- 182; gh <- 220; gmax <- 82
col_chart("两组总分分布", gx, gy, gw, gh, g_labs,
          list(list(name = "集中组", values = gc_pct, colour = coral),
               list(name = "分散组", values = gd_pct, colour = ocean)),
          gmax, gap = 75L, overlap = -15L)
rule("成绩底轴", gx, gy + gh, gw, 0, faint, 0.9)
for (i in 1:4) {
  cx <- gx + (i - 0.5) * gw / 4
  dx <- 42
  yc <- gy + gh * (1 - gc_pct[i] / gmax)
  yd <- gy + gh * (1 - gd_pct[i] / gmax)
  txt(sprintf("%.1f%%", gc_pct[i]), cx - dx - 34, yc - 24, 68, 22, CAP, coral, TRUE, "center", "num")
  txt(sprintf("%.1f%%", gd_pct[i]), cx + dx - 34, yd - 24, 68, 22, CAP, teal, TRUE, "center", "num")
  txt(g_labs[i], cx - 64, gy + gh + 8, 128, 22, CAP, ink, FALSE, "center", "zh")
}
rect_box("图例集中", 56, 146, 14, 14, coral)
txt("集中组 658 条，均分 8.08", 76, 141, 250, 24, CAP, ink, FALSE, "left", "zh")
rect_box("图例分散", 356, 146, 14, 14, ocean)
txt("分散组 2,879 条，均分 8.81", 376, 141, 260, 24, CAP, ink, FALSE, "left", "zh")

txt("问题是：集中组少 0.73 分，真是因为赶在最后一天写吗？",
    56, 444, 848, 30, H3, ink, TRUE, "center")

# ==============================================================================
# SLIDE 6: 活跃时段分布差异 —— 去掉重复比例，只留干净分布
# ==============================================================================
slide("两组活跃时段数几乎错开，不能直接比均分",
      "横线表示从 25% 分位到 75% 分位的活跃时段数范围，圆点为中位数。")

qx <- 240; qw <- 610; qlim <- c(0, 60)
Q <- scale_x(qx, qw, qlim)
qy <- c(226, 336)
qlayers <- list(
  seg("分散25分位参考", c(20.5, 20.5), c(0.6, 2.4), "9BB0AE", 1.1, TRUE),
  seg("集中四分位", c(qc[1], qc[3]), c(2, 2), coral, 9),
  seg("分散四分位", c(qd[1], qd[3]), c(1, 1), ocean, 9),
  dot("集中中位数", qc[2], 2, coral, 18),
  dot("分散中位数", qd[2], 1, ocean, 18)
)
xy_chart("两组活跃时段四分位分布", qx - 20, 168, qw + 40, 224, c(-2, 62), c(0.5, 2.5), qlayers)
axis_labels(qx, 396, qw, qlim, seq(0, 60, 10), as.character(seq(0, 60, 10)))

txt("集中组", 56, qy[1] - 14, 150, 28, H3, coral, TRUE)
txt("3 次",  Q(qc[1]) - 36, qy[1] + 18, 72, 22, CAP, coral, FALSE, "center", "zh")
txt("8 次",  Q(qc[2]) - 42, qy[1] - 46, 84, 30, VAL, coral, TRUE, "center", "zh")
txt("20 次", Q(20.5) - 62,  qy[1] + 18, 54, 22, CAP, coral, FALSE, "right", "zh")

txt("分散组", 56, qy[2] - 14, 150, 28, H3, teal, TRUE)
txt("21 次", Q(20.5) + 8,   qy[2] + 18, 54, 22, CAP, teal, FALSE, "left", "zh")
txt("36 次", Q(qd[2]) - 46, qy[2] - 46, 92, 30, VAL, teal, TRUE, "center", "zh")
txt("54 次", Q(qd[3]) - 36, qy[2] + 18, 72, 22, CAP, teal, FALSE, "center", "zh")

txt("集中组四分之三不超过 20 次，分散组四分之三不少于 21 次。",
    56, 444, 848, 30, H3, ink, TRUE, "center")

# ==============================================================================
# SLIDE 7: 分档对照 —— 直接点破 2 至 5 次极少记录异常偏高！
# ==============================================================================
slide("按活跃时段分档看，2 至 5 次反常偏高",
      paste0("集中组有 ", sprintf("%.1f%%", low_conc_pct), " 只有 2 至 5 次活跃时段，均分却高达 8.53 分。"))

ex <- 108; ew <- 744; ey <- 182; eh <- 218; emax <- 10.6
col_chart("分档平均得分", ex, ey, ew, eh, b_labs,
          list(list(name = "集中组", values = bc_mean, colour = coral),
               list(name = "分散组", values = bd_mean, colour = ocean)),
          emax, gap = 75L, overlap = -15L)
rule("分档底轴", ex, ey + eh, ew, 0, faint, 0.9)
for (i in 1:5) {
  cx <- ex + (i - 0.5) * ew / 5
  dx <- 34
  yc <- ey + eh * (1 - bc_mean[i] / emax)
  yd <- ey + eh * (1 - bd_mean[i] / emax)
  txt(sprintf("%.2f", bc_mean[i]), cx - dx - 28, yc - 22, 56, 20, CAP, coral, TRUE, "center", "num")
  txt(sprintf("%.2f", bd_mean[i]), cx + dx - 28, yd - 22, 56, 20, CAP, teal, TRUE, "center", "num")
  txt(b_labs[i], cx - 56, ey + eh + 8, 112, 22, CAP, ink, FALSE, "center", "zh")
  txt(paste0(bc_n[i], " vs ", bd_n[i], " 条"), cx - 64, ey + eh + 29, 128, 20, 11, muted, FALSE, "center", "zh")
}
rect_box("分档图例集中", 56, 146, 14, 14, coral)
txt("集中组平均分", 76, 141, 130, 24, CAP, ink)
rect_box("分档图例分散", 218, 146, 14, 14, ocean)
txt("分散组平均分", 238, 141, 130, 24, CAP, ink)

txt("2 至 5 次混杂了熟练快写、本地写好粘贴或抄袭，仅靠日志无法区分。",
    56, 448, 848, 28, BODY, ink, TRUE, "center")

# ==============================================================================
# SLIDE 8: 回归模型 —— 讲透「模型算的不是各组几分，而是平均分差 β」
# ==============================================================================
slide("回归算的不是各组几分，而是平均分差",
      "给每份作业留独立基准分，再控制活跃时段数，单独估计 β。",
      style = "模型")
obj("math", "多元线性回归方程", 48, 150, 864, 122)
call_x <- c(101, 269, 453, 658, 841)
call_lbl <- c("作业得分", "作业基准分", "组别与待估分差", "活跃时段数", "随机误差")
for (i in 1:5) {
  is_hi <- (i == 3)
  rule(paste("公式标引", i), call_x[i], 274, 0, 27, if (is_hi) coral else "98AFAC", if (is_hi) 1.5 else 1.1)
  txt(call_lbl[i], call_x[i] - (if (is_hi) 92 else 60), 306, if (is_hi) 184 else 120, 32, H3, if (is_hi) coral else muted, is_hi, "center")
}
txt("β 是我们要算的分差，G 为 1 集中组、0 分散组", 155, 348, 650, 26, CAP, coral, FALSE, "center")
txt("作业和活跃时段数相同时，β 就是集中组减分散组的平均分差。", 41, 416, 878, 36, H3, ink, TRUE, "center")

# ==============================================================================
# SLIDE 9: 跨学生三步回归结果 + 首次解释「95% 置信区间」+ 剔除极少时段核查
# ==============================================================================
slide(paste0("控制作业和活跃时段后，分差从 ", gap(scores$estimate[1]), " 缩到 ", gap(scores$estimate[3]), " 分"),
      "横线为 95% 置信区间，表示分差可能的合理范围；跨过 0 就看不出哪组更高。")
nm <- c("直接比较均分", "控制作业差异", "再控制活跃时段")
interval_plot(scores, 255, 178, 486, 226, c(-1.25, .40), c(-1.2, -.9, -.6, -.3, 0, .3),
              3L, nm, c("91A8AB", "91A8AB", teal))
txt("集中组减分散组", 56, 138, 185, 26, CAP, muted)
txt("固定共有作业 3,537 条记录", 255, 138, 460, 26, CAP, muted)
txt("分差，单位分", 748, 138, 151, 26, CAP, muted, FALSE, "right")
for (i in 1:3) {
  yy <- 178 + (i - .5) * 226 / 3
  txt(nm[i], 56, yy - 18, 196, 36, H3, if (i == 3) teal else ink, i == 3)
  txt(delta(scores$estimate[i]), 744, yy - 24, 155, 48, VAL,
      if (i == 3) teal else ink, TRUE, "right", "num")
}
txt(paste0("剔除 2 至 5 次极少记录后，剩余 ", number(nrow(sh6)),
           " 条，调整分差为 ", delta(iv6[["estimate"]]), " 分，区间 ",
           range_txt(iv6[["lower"]], iv6[["upper"]]), " 仍跨过零。"),
    56, 444, 848, 28, CAP, muted, FALSE, "center")

# ==============================================================================
# SLIDE 10: 不同学生一对一配对 299 对（首次定义「配对」）
# ==============================================================================
slide(paste0("同一作业按相近活跃时段配对，集中组平均低 ", gap(checks$estimate), " 分"),
      "配对指同作业各挑 1 人，活跃时段数最多差 20%，每人只用一次，不看分数。")
txt(paste(checks$pairs, "对"), 55, 146, 217, 64, STAT, ink, TRUE, "left", "zh")
txt(paste0("配对后两组中位数都是 19 次；95% 区间为 ",
           range_txt(checks$lower, checks$upper), "。"),
    267, 166, 635, 32, BODY, muted)
g <- c(checks$lower_count, checks$tied, checks$higher)
catnames <- c("分散组更高", "同分", "集中组更高")
bar_chart("配对后的分数高低", 56, 232, 844, 108, catnames, g, c(teal, "E1EBE9", coral),
          sum(g), 0L, stacked = TRUE)
centres <- 56 + 844 * (cumsum(g) - g / 2) / sum(g)
for (i in 1:3) {
  c1 <- if (i == 2) ink else white
  txt(paste0(g[i], " 对"), centres[i] - 92, 246, 184, 38, VAL, c1, TRUE, "center", "zh")
  txt(catnames[i], centres[i] - 88, 287, 176, 28, BODY, c1, FALSE, "center", "zh")
}
txt(paste0("其中 ", checks$both_full, " 对双方均满分"), centres[2] - 165, 348, 330, 26, CAP, muted, FALSE, "center", "zh")
txt("近一半配对得分相同，呼应第 5 页的满分天花板。", 56, 404, 848, 32, H3, ink, TRUE)
txt(paste0("换另外 4 种分组门槛重新配对，平均分差仍在 ", gap(max(cut$estimate)), " 至 ",
           gap(min(cut$estimate)), " 分之间，全部跨过零。"),
    56, 442, 848, 26, CAP, muted)

# ==============================================================================
# SLIDE 11: 同人对比第 1 页 —— 首次定义「同人对比」+ 385 人森林图
# ==============================================================================
slide("同一个人自己比，差距也在缩小",
      paste0("同人对比指同班同学期两种安排都试过的 ", length(both_keys),
             " 人，共 ", number(nrow(ws_data)), " 条，每人权重相同。"),
      section = "同人对比与结论")
ws_nm <- ws_scores$model
interval_plot(ws_scores, 255, 182, 486, 244, c(-1.30, .35), c(-1.2, -.9, -.6, -.3, 0, .3),
              3L, ws_nm, c("91A8AB", "91A8AB", teal))
txt("集中组减分散组", 56, 140, 185, 26, CAP, muted)
txt("排除了个人编程基础等稳定差异", 255, 140, 460, 26, CAP, muted)
txt("分差，单位分", 748, 140, 151, 26, CAP, muted, FALSE, "right")
for (i in 1:3) {
  yy <- 182 + (i - .5) * 244 / 3
  txt(ws_nm[i], 56, yy - 18, 196, 36, H3, if (i == 3) teal else ink, i == 3)
  txt(delta(ws_scores$estimate[i]), 744, yy - 24, 155, 48, VAL,
      if (i == 3) teal else ink, TRUE, "right", "num")
}
txt(paste0("控制作业与活跃时段后，95% 区间为 ",
           range_txt(ws_scores$lower[3], ws_scores$upper[3]), "，跨过零。"),
    56, 456, 848, 28, BODY, ink, TRUE, "center")

# ==============================================================================
# SLIDE 12: 同人对比第 2 页 —— 175 人配对堆叠图
# ==============================================================================
slide("同一个人活跃时段也拉平，86 人两次同分",
      "给每位同学各挑 1 份集中和 1 份分散作业，活跃时段数相差不超过 20%。")
txt(paste(ws_M, "人"), 55, 146, 217, 64, STAT, ink, TRUE, "left", "zh")
txt(paste0("配对后两种安排中位数都是 18 次；95% 区间为 ",
           range_txt(ws_lo, ws_hi), "。"),
    245, 166, 655, 32, BODY, muted)
wsg <- c(ws_disp_hi, ws_tied, ws_conc_hi)
wscats <- c("分散组更高", "两次同分", "集中组更高")
bar_chart("同人配对的分数高低", 56, 232, 844, 108, wscats, wsg, c(teal, "E1EBE9", coral),
          sum(wsg), 0L, stacked = TRUE)
wsc <- 56 + 844 * (cumsum(wsg) - wsg / 2) / sum(wsg)
for (i in 1:3) {
  c1 <- if (i == 2) ink else white
  txt(paste0(wsg[i], " 人"), wsc[i] - 92, 246, 184, 38, VAL, c1, TRUE, "center", "zh")
  txt(wscats[i], wsc[i] - 88, 287, 176, 28, BODY, c1, FALSE, "center", "zh")
}
txt(paste0("其中 ", ws_both_full, " 人两次均满分"), wsc[2] - 165, 348, 330, 26, CAP, muted, FALSE, "center", "zh")
txt(paste0("集中组平均低 ", gap(ws_mean), " 分，区间跨过零。"), 56, 404, 848, 32, H3, ink, TRUE)
txt("同分的人里几乎全是两次满分，总分同样很难再拉开差距。", 56, 442, 848, 26, CAP, muted)

# ==============================================================================
# SLIDE 13: 结论与边界
# ==============================================================================
slide("结论：目前不能证明分散写一定提分",
      "控制作业和活跃时段后，跨学生和同人对比的差距都不明显。",
      style = "追问")
end_rows <- list(
  c("极少时段", coral, "2 至 5 次记录混有熟练快写、线下粘贴或抄袭，日志无法区分。"),
  c("突击代价", teal,  "时间更紧、压力更大；分散写也可能中断分心。"),
  c("研究边界", ink,   "10 分小作业不能外推大项目，同人做的仍是不同作业。")
)
for (i in seq_along(end_rows)) {
  yy <- 182 + (i - 1) * 76
  txt(end_rows[[i]][1], 56, yy, 130, 32, H3, end_rows[[i]][2], TRUE)
  txt(end_rows[[i]][3], 200, yy, 700, 32, BODY, ink, FALSE)
  rule(paste0("结论分隔线", i), 56, yy + 52, 848, 0, "D8E4E2", 0.9)
}
txt("现有数据还看不出早写能提分，关键在有效投入与留出检查时间。", 56, 430, 848, 32, H3, ink, TRUE)

# ==============================================================================
# Base R UTF-8 JSON serializer
# ==============================================================================
as_json <- function(x) {
  if (is.list(x)) {
    parts <- vapply(x, as_json, character(1), USE.NAMES = FALSE)
    if (is.null(names(x))) return(paste0("[", paste(parts, collapse = ","), "]"))
    fields <- paste0(encodeString(names(x), quote = '"'), ":", parts)
    return(paste0("{", paste(fields, collapse = ","), "}"))
  }
  if (is.null(x)) return("null")
  stopifnot(length(x) == 1L, !is.na(x))
  if (is.logical(x)) return(if (x) "true" else "false")
  if (is.numeric(x)) return(num(x))
  encodeString(enc2utf8(x), quote = '"')
}
cat(enc2utf8(as_json(pages)))
