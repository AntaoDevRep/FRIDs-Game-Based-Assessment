## ------------------------------------------------------------
## qc_compute_one()
## 功能：
##   对单个传感器（或单个组合信号）的原始压力序列进行质控（QC）计算，
##   基于校准阶段得到的 min/max 阈值对压力信号进行标准化，
##   并输出一行 QC 汇总结果（便于 bind_rows 后导出 CSV）。
##
## 核心思想：
##   1) 先将传感器读数与阈值（min/max）统一到同一数值域（必要时翻转）
##   2) 用 z = (x - minPre) / (maxPre - minPre) 得到无界标准化
##   3) 计算覆盖率（落在[0,1]）、越界程度、连续越界时长、动态范围利用率、
##      以及上限可达性（z95/z99/headroom 等）等 QC 指标。
##
## 输入（df）需要包含：
##   - t_col: 时间戳列
##   - x_col: 原始传感器读数列（pre 域或 x 域）
##   - min_col/max_col: 校准阈值列（与 x_col 同域；若 flip=TRUE 会一起翻转）
##
## 输出：
##   - 返回 qc_row：单行 data.frame，包含各项 QC 指标与元数据字段
## ------------------------------------------------------------

qc_compute_one <- function(df,
                           t_col,                 # 时间列名（字符串），如 "timeStamp"
                           x_col,                 # 传感器读数列名（字符串），如 "leftMet5Pre"
                           min_col,               # 校准下阈值列名（字符串），如 "Thres.leftMtkMinPre"
                           max_col,               # 校准上阈值列名（字符串），如 "Thres.leftMtkMaxPre"
                           flip = TRUE,           # 是否翻转到 x 域：x <- flip_const - x
                           flip_const = 4096,     # 翻转常数（ADC 量程），如 4096
                           test_section = NA_character_, # 数据集/测试段标记（可选）
                           path = NA_character_          # 数据路径（可选）
) {
  
  # -----------------------------
  # 0) 输入检查：df 必须是 data.frame
  # -----------------------------
  stopifnot(is.data.frame(df))
  
  # 将需要的列名统一收集，便于一次性检查
  cols <- c(t_col, x_col, min_col, max_col)
  
  # 检查缺失列（如果 df 中不存在这些列名，直接 stop）
  missing_cols <- setdiff(cols, names(df))
  if (length(missing_cols) > 0) {
    stop("Missing columns in df: ", paste(missing_cols, collapse = ", "))
  }
  
  # -----------------------------
  # 1) 抽取并重命名关键列：统一为 t, x, min, max
  #    好处：后续计算不依赖外部原始列名
  # -----------------------------
  d <- data.frame(
    t   = df[[t_col]],      # 时间
    x   = df[[x_col]],      # 原始读数（pre 域或 x 域，取决于 flip）
    min = df[[min_col]],    # 校准下阈值
    max = df[[max_col]]     # 校准上阈值
  )
  
  # -----------------------------
  # 2) 清洗：只保留 t/x/min/max 全为有限值的行
  #    避免 NA/Inf 干扰分位数、均值等计算
  # -----------------------------
  d <- d[is.finite(d$t) & is.finite(d$x) & is.finite(d$min) & is.finite(d$max), , drop = FALSE]
  
  # 时间排序：确保 diff(t)、连续段(rle) 的含义正确
  d <- d[order(d$t), , drop = FALSE]
  
  # 样本太少时，分位数与 rle 不稳定：直接返回提示
  if (nrow(d) < 5) {
    return(data.frame(
      test_path  = path,
      test_label = test_section,
      pre_col_name = x_col,
      n = nrow(d),
      note = "Not enough samples for QC",
      row.names = NULL
    ))
  }
  
  # -----------------------------
  # 3) 翻转（可选）：pre 域 -> x 域
  #    你的传感器定义：空载 pre≈4096，压力越大 pre 越小
  #    翻转后：空载 x≈0，压力越大 x 越大，更直观
  #    同时阈值 min/max 必须保持同域，因此也要一起翻转
  # -----------------------------
  if (isTRUE(flip)) {
    d$x   <- flip_const - d$x
    d$min <- flip_const - d$min
    d$max <- flip_const - d$max
  }
  
  # -----------------------------
  # 4) 提取代表性阈值：用中位数（抗异常值）
  #    denom 为标准化分母，必须 > 0
  # -----------------------------
  minPre <- stats::median(d$min, na.rm = TRUE)
  maxPre <- stats::median(d$max, na.rm = TRUE)
  denom  <- maxPre - minPre
  
  # 阈值异常：无法标准化，直接返回带 note 的行
  if (!is.finite(denom) || denom <= 0) {
    return(data.frame(
      test_path  = path,
      test_label = test_section,
      pre_col_name = x_col,
      pre_min_thres = min_col,
      pre_max_thres = max_col,
      pre_flip = flip,
      pre_flip_const = flip_const,
      n = nrow(d),
      minPre = minPre,
      maxPre = maxPre,
      denom = denom,
      note = "Invalid thresholds: maxPre - minPre <= 0",
      row.names = NULL
    ))
  }
  
  # -----------------------------
  # 5) 标准化：z（无界）与 zc（夹紧到[0,1]）
  #    z 是“真实标准化结果”，zc 模拟游戏端常用的 clamp
  # -----------------------------
  d$z  <- (d$x - minPre) / denom
  d$zc <- pmin(1, pmax(0, d$z))
  
  # -----------------------------
  # 6) 采样统计：dt_med、fs_est、duration
  #    用 median(dt) 处理不均匀采样更稳健
  # -----------------------------
  dt_vec <- diff(as.numeric(d$t))
  dt_vec <- dt_vec[is.finite(dt_vec) & dt_vec > 0]
  dt_med <- if (length(dt_vec) > 0) stats::median(dt_vec) else NA_real_
  fs_est <- if (is.finite(dt_med) && dt_med > 0) 1 / dt_med else NA_real_
  duration_sec <- as.numeric(max(d$t) - min(d$t))
  
  # -----------------------------
  # 7) 覆盖率/越界率：在[0,1]、低于0、高于1 的比例
  # -----------------------------
  p_in   <- mean(d$z >= 0 & d$z <= 1, na.rm = TRUE)
  p_low  <- mean(d$z < 0, na.rm = TRUE)
  p_high <- mean(d$z > 1, na.rm = TRUE)
  
  # -----------------------------
  # 8) 越界严重度：越界不只看比例，也看越界的“幅度深度”
  # -----------------------------
  s_low  <- mean(pmax(0, -d$z), na.rm = TRUE)
  s_high <- mean(pmax(0,  d$z - 1), na.rm = TRUE)
  
  # -----------------------------
  # 9) 连续越界时长准备：dt、low/high 标记
  #    dt[i] 表示从 i-1 到 i 的间隔，首项设 0
  # -----------------------------
  d$dt <- c(0, diff(as.numeric(d$t)))
  d$low_flag  <- (d$z < 0)
  d$high_flag <- (d$z > 1)
  
  # -----------------------------
  # 10) 计算“最长连续 TRUE 段时长”
  #     interval_true 用相邻两点都 TRUE 定义“区间属于该段”
  #     再对 interval_true 做 rle，并把区间映射回 dt 求和
  # -----------------------------
  longest_true_duration <- function(flag, dt) {
    flag <- as.logical(flag)
    if (length(flag) < 2) return(0)
    
    interval_true <- flag[-length(flag)] & flag[-1]
    if (!any(interval_true, na.rm = TRUE)) return(0)
    
    r <- rle(interval_true)
    ends <- cumsum(r$lengths)
    starts <- ends - r$lengths + 1
    true_runs <- which(r$values)
    
    run_durs <- vapply(true_runs, function(k) {
      sum(dt[(starts[k] + 1):(ends[k] + 1)], na.rm = TRUE)
    }, numeric(1))
    
    max(run_durs, na.rm = TRUE)
  }
  
  L_low_max_sec  <- longest_true_duration(d$low_flag,  d$dt)
  L_high_max_sec <- longest_true_duration(d$high_flag, d$dt)
  
  # -----------------------------
  # 11) 动态范围利用率 U：游戏期 5%~95% 的幅度占阈值跨度 denom 的比例
  # -----------------------------
  qx05 <- as.numeric(stats::quantile(d$x, 0.05, na.rm = TRUE, type = 7))
  qx95 <- as.numeric(stats::quantile(d$x, 0.95, na.rm = TRUE, type = 7))
  U <- (qx95 - qx05) / denom
  
  # -----------------------------
  # 12) 上限可达性（maxPre 是否过高）：
  #     z95/z99/p_top90/headroom
  # -----------------------------
  z95 <- as.numeric(stats::quantile(d$z, 0.95, na.rm = TRUE, type = 7))
  z99 <- as.numeric(stats::quantile(d$z, 0.99, na.rm = TRUE, type = 7))
  p_top90  <- mean(d$z > 0.90, na.rm = TRUE)
  headroom <- 1 - z95
  
  # -----------------------------
  # 13) 汇总输出：一行 data.frame（便于 bind_rows / write.csv）
  # -----------------------------
  qc_row <- data.frame(
    # 元信息
    test_path   = path,
    test_label  = test_section,
    pre_col_name = x_col,
    pre_min_thres = min_col,
    pre_max_thres = max_col,
    pre_flip = flip,
    pre_flip_const = flip_const,
    
    # 样本量
    n = nrow(d),
    
    # 阈值（flip 后的 x 域）
    minPre = minPre,
    maxPre = maxPre,
    denom  = denom,
    
    # 采样统计
    dt_med = dt_med,
    fs_est = fs_est,
    duration_sec = duration_sec,
    
    # 覆盖率
    p_in   = p_in,
    p_low  = p_low,
    p_high = p_high,
    
    # 越界严重度
    s_low  = s_low,
    s_high = s_high,
    
    # 最长连续越界时长
    L_low_max_sec  = L_low_max_sec,
    L_high_max_sec = L_high_max_sec,
    
    # x 域分位数与利用率
    qx05 = qx05,
    qx95 = qx95,
    U    = U,
    
    # 上限可达性
    z95 = z95,
    z99 = z99,
    p_top90 = p_top90,
    headroom = headroom,
    
    row.names = NULL
  )
  
  # 返回单行 QC 结果
  return(qc_row)
}










# ------------------------------------------------------------------------------
# winner_qc_plots()
# 功能：
#   1) 对“多传感器取最大值（max-of-sensors）控制信号”的数据，计算每个时间点
#      哪一个传感器在 x 域（x = flip_const - pre）中贡献最大（winner）。
#   2) 生成三类输出：
#      - winner_df：逐时间点（可含 taskId）赢家结果表
#      - p_stripe：winner 随时间的“条纹图/热图”（tile stripe）
#      - prop_df + p_prop_bar/p_prop_pie：各传感器成为 winner 的占比（条形图 + 可选饼图）
#
# 典型用途：
#   - 你用多个足底区域传感器的最大值来控制游戏时，检查“控制主要依赖哪颗传感器”
#   - 快速发现某颗传感器长期不工作/很少参与（占比接近 0）
#   - 对比不同 trial / 不同脚 / 不同区域的贡献结构
# ------------------------------------------------------------------------------

winner_qc_plots <- function(df,
                            t_col = "timeStamp",     # 时间戳列名（数值/可比较）
                            task_col = "taskId",     # 任务编号列名（用于分面/分组）
                            sensor_cols = c("leftMet1Pre", "leftMet3Pre", "leftMet5Pre",
                                            "leftHalluxPre", "leftToesPre"), # 参与 winner 的传感器 pre 列
                            flip_const = 4096,       # 翻转常数：x = flip_const - pre
                            labels = NULL,           # 传感器显示名称；缺省就用 sensor_cols
                            facet_by_task = TRUE,    # 是否按 taskId 分面显示条纹图
                            make_pie = TRUE,         # 是否输出饼图
                            title_stripe = "Winner stripe over time (max-of-sensors control)",
                            title_prop = "Winner proportion (sensor contribution)") {
  
  # ---- 依赖包检查：没有包就直接报错，避免运行到一半才失败 ----
  if (!requireNamespace("dplyr", quietly = TRUE)) stop("Need package: dplyr")
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("Need package: ggplot2")
  # scales 用于 percent/percent_format；这里不强制 stop，但若缺少会在绘图时报错
  if (!requireNamespace("scales", quietly = TRUE)) stop("Need package: scales")
  
  # ---- 输入列检查：确认 df 里包含所有必要列 ----
  need <- c(t_col, task_col, sensor_cols)               # 需要的列：时间、任务、各传感器
  miss <- setdiff(need, names(df))                      # 找出缺失列
  if (length(miss) > 0) stop("df is missing columns: ", paste(miss, collapse = ", "))
  
  # ---- labels 默认值与长度检查 ----
  if (is.null(labels)) labels <- sensor_cols            # 若未提供 labels，就用列名作为标签
  if (length(labels) != length(sensor_cols)) {          # labels 与传感器数量必须一一对应
    stop("labels must have same length as sensor_cols")
  }
  
  # ---- 只先抽取 taskId 与 time 两列，后续把 winner 加回这个表里 ----
  # 使用 .data[[...]] 允许传入字符串列名，避免 NSE（非标准评估）问题
  tmp <- df |>
    dplyr::transmute(
      taskId = .data[[task_col]],                       # 统一命名为 taskId，便于后续 facet/grid
      t      = .data[[t_col]]                           # 统一命名为 t
    )
  
  # ---- 构造 x 域矩阵：x_i = flip_const - pre_i ----
  # 说明：
  #   原传感器是 pre 域：空载接近 flip_const（例如 4096），压力越大 pre 越小
  #   翻转后 x 域：空载接近 0，压力越大 x 越大
  #   winner = 哪一颗传感器在 x 域值最大（对控制贡献最大）
  xmat <- sapply(sensor_cols, function(nm) flip_const - df[[nm]]) # 每列是一个传感器的 x 值
  colnames(xmat) <- labels                                        # 给矩阵列设置更友好的标签
  
  # ---- 清洗：只保留 t、taskId 以及所有传感器 x 都是有限数值的行 ----
  # 先要求 t 与 taskId 都是有限
  ok <- is.finite(tmp$t) & is.finite(tmp$taskId)
  # 再要求每一行的所有传感器 x 都是有限（非 NA/NaN/Inf）
  ok <- ok & apply(xmat, 1, function(r) all(is.finite(r)))
  # 按 ok 过滤 tmp 与 xmat，drop = FALSE 确保仍是 data.frame / matrix
  tmp  <- tmp[ok, , drop = FALSE]
  xmat <- xmat[ok, , drop = FALSE]
  
  # ---- 计算 winner：每一行取 x 最大的传感器索引 ----
  win_idx <- apply(xmat, 1, which.max)                  # 返回 1..K 的索引（K=传感器数）
  # 将索引映射回标签，并固定 levels 顺序，保证图例顺序可控
  tmp$winner <- factor(labels[win_idx], levels = labels)
  
  # winner_df：最终用于画图/汇总的长表（每个时间点一个 winner）
  winner_df <- tmp
  
  # ---- 条纹图：x 轴时间，y 固定为 1，用 fill 显示 winner ----
  p_stripe <- ggplot2::ggplot(
    winner_df,
    ggplot2::aes(x = .data$t, y = 1, fill = .data$winner)
  ) +
    ggplot2::geom_tile(height = 1) +                    # 用 tile 形成“条纹”
    ggplot2::scale_y_continuous(NULL, breaks = NULL) +  # 隐藏 y 轴（没有实际意义）
    ggplot2::labs(title = title_stripe, x = "time", fill = "winner")
  
  # ---- 可选：按 taskId 分面显示条纹图 ----
  if (facet_by_task) {
    p_stripe <- p_stripe +
      # 注意：如果你想“一列多行”更常见写法是 facet_grid(taskId ~ .)
      # 你这里用了 facet_grid(. ~ taskId)，这会把 taskId 放到列方向。
      # 若你希望 taskId 纵向排列（更像“每个任务一条”），推荐改成：facet_grid(taskId ~ .)
      ggplot2::facet_grid(. ~ taskId, scales = "free", space = "free", switch = "y") +
      ggplot2::theme(
        strip.placement = "outside",                    # strip 放到面板外侧
        strip.background = ggplot2::element_blank(),    # strip 背景去掉（更干净）
        strip.text.y.left = ggplot2::element_text(angle = 0) # strip 文字不旋转
      )
  }
  
  # ---- winner 占比表：统计每个传感器成为 winner 的频率 ----
  prop_df <- as.data.frame(prop.table(table(winner_df$winner))) # prop.table 转成比例
  names(prop_df) <- c("winner", "prop")                         # 重命名列
  prop_df$winner <- factor(prop_df$winner, levels = labels)     # 固定顺序，避免图例/坐标乱序
  
  # ---- 占比条形图：更适合 QC（读数更准确） ----
  p_prop_bar <- ggplot2::ggplot(prop_df, ggplot2::aes(x = winner, y = prop)) +
    ggplot2::geom_col() +                                      # 柱状图
    ggplot2::geom_text(                                        # 在柱顶显示百分比
      ggplot2::aes(label = scales::percent(prop, accuracy = 1)),
      vjust = -0.3
    ) +
    ggplot2::scale_y_continuous(
      labels = scales::percent_format(accuracy = 1),            # y 轴也显示百分比
      expand = ggplot2::expansion(mult = c(0, 0.10))            # 顶部留空，避免文字被切掉
    ) +
    ggplot2::labs(title = title_prop, x = "sensor", y = "proportion")
  
  # ---- 可选：占比饼图（更适合展示，但读数不如条形图精确） ----
  p_prop_pie <- NULL
  if (make_pie) {
    
    # 为饼图计算每块扇形 label 的 y 位置（累计比例的中点）
    prop_df_pie <- prop_df %>%
      dplyr::arrange(desc(winner)) %>%                         # 调整扇形顺序（可按需改）
      dplyr::mutate(
        ypos = cumsum(prop) - 0.5 * prop,                      # 每块扇形的中心位置
        lab  = scales::percent(prop, accuracy = 1)             # 文字标签，如 "65%"
      )
    
    # 画饼图：先画柱，再 coord_polar 转极坐标
    p_prop_pie <- ggplot2::ggplot(prop_df_pie, ggplot2::aes(x = "", y = prop, fill = winner)) +
      ggplot2::geom_col(width = 1) +
      ggplot2::coord_polar(theta = "y") +
      ggplot2::geom_text(                                      # 在扇形内部标注百分比
        ggplot2::aes(y = ypos, label = lab),
        color = "white", size = 4
      ) +
      ggplot2::labs(title = paste0(title_prop, " (pie)"), x = NULL, y = NULL, fill = "sensor") +
      ggplot2::theme_void()                                    # 去掉坐标轴/背景
    
  }
  
  # ---- 返回：数据 + 图对象，方便外部继续组合排版/保存 ----
  list(
    winner_df   = winner_df,   # 每个时间点 winner（含 taskId、t、winner）
    prop_df     = prop_df,     # 总体占比表（winner, prop）
    p_stripe    = p_stripe,    # 条纹图
    p_prop_bar  = p_prop_bar,  # 占比条形图（含百分比标注）
    p_prop_pie  = p_prop_pie   # 占比饼图（可选，含百分比标注）
  )
}




# ------------------------------------------------------------------------------
# qc_plot_from_AC_df()
# 功能：
#   输入：已经准备好的 plot_df（必须含 taskId、t、x、minPre、maxPre、denom、z、zc 等列）
#   输出：一组用于质控（QC）的 ggplot 图对象 + 关键统计量
#
#   该函数会：
#     (1) 计算关键指标：z95 / z99 / p(z>0.9) / headroom（用于评价 maxPre 是否过高）
#     (2) 生成 4 张 QC 图：
#         - p1：x(t) + 阈值线（minPre/maxPre），按 taskId 分面，并可选择反向 x 轴（flip_p1）
#         - p2：z(t) + 0/1 线，按 taskId 分面
#         - p_unload：在 z(t) 上高亮卸载区间（x <= unload_thr）
#         - p_hist：z 的直方图 + 关键竖线（z95/z99/0.9/1.0）
#     (3) 可选用 patchwork 将四张图拼成一个 panel（2x2）
#
# 注意：
#   - 本函数不负责生成 plot_df（你需要在外部先把原始 df 变换成 plot_df）
#   - plot_df 中的 x/minPre/maxPre/z 必须已经在同一域（例如翻转后的 x 域），并且 denom > 0
# ------------------------------------------------------------------------------

qc_plot_from_AC_df <- function(plot_df,
                               t_col = "t",               # 时间列名（默认 t）
                               unload_thr = 5,            # 卸载判定阈值：x <= unload_thr 视为卸载
                               z_ylim = c(-0.3, 1.05),    # z(t) 图的 y 轴显示范围
                               z_xlim_hist = c(-0.3, 1.05),# 直方图的 x 轴显示范围（z 的范围）
                               bins = 40,                 # 直方图 bins 数
                               make_panel = TRUE,         # 是否输出拼版 panel
                               flip_p1 = FALSE            # 是否把 p1 的 x 轴反向（你现在用 scale_y_reverse 实现）
) {
  
  # ---- deps: 检查依赖包 ----
  # 只在缺少 ggplot2/patchwork 时停止，避免运行到一半才报错
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("Need package: ggplot2")
  if (make_panel && !requireNamespace("patchwork", quietly = TRUE)) {
    stop("Need package: patchwork (or set make_panel = FALSE)")
  }
  
  # ---- checks: 检查 plot_df 是否包含必需列 ----
  # t_col 是字符串变量，因此把它也作为必需列之一
  need <- c(t_col, "x", "minPre", "maxPre", "denom", "z", "zc", "taskId")
  miss <- setdiff(need, names(plot_df))
  if (length(miss) > 0) stop("plot_df is missing columns: ", paste(miss, collapse = ", "))
  
  # ---- basic sanity: denom 合理性检查 ----
  # denom = maxPre - minPre。若 denom 非有限或 <= 0，标准化 z 会不可靠/报错
  # 这里用 warning 提醒，但不强行 stop（因为你可能还想看原始图形调试）
  if (any(!is.finite(plot_df$denom)) || all(plot_df$denom <= 0, na.rm = TRUE)) {
    warning("denom seems non-positive or non-finite for many rows; check minPre/maxPre.")
  }
  
  # ---- scalar threshold lines: 用中位数提取全局阈值 ----
  # plot_df 可能每行都重复存着阈值，也可能阈值随时间轻微变化
  # 用 median 取一个“代表性阈值”，用来画横线更稳健
  minPre_s <- stats::median(plot_df$minPre, na.rm = TRUE)
  maxPre_s <- stats::median(plot_df$maxPre, na.rm = TRUE)
  
  # ---- key metrics: 计算评价 maxPre 合理性的关键数值 ----
  # z95/z99: z 分布的高分位（越接近 1 表示越接近到达 maxPre）
  # p_top90: z > 0.9 的比例（是否经常接近上限）
  # headroom = 1 - z95：最核心的“上端剩余空间”（越接近 0 越理想；>0 表示 maxPre 偏高）
  z95 <- as.numeric(stats::quantile(plot_df$z, 0.95, na.rm = TRUE))
  z99 <- as.numeric(stats::quantile(plot_df$z, 0.99, na.rm = TRUE))
  p_top90 <- mean(plot_df$z > 0.9, na.rm = TRUE)
  headroom <- 1 - z95
  
  # ---- stats_out: 把关键统计封装成 list 便于外部保存/汇总 ----
  stats_out <- list(
    minPre = minPre_s,
    maxPre = maxPre_s,
    z95 = z95,
    z99 = z99,
    p_top90 = p_top90,
    headroom = headroom
  )
  
  # ---- 任务顺序控制：将 taskId 转成 factor 并反序 levels ----
  # 这会影响 facet 的 strip 顺序
  # 你这里设为 rev(sort(unique(taskId)))：意味着 strip 按 taskId 从大到小排列
  # 如果你想从小到大，只需要去掉 rev()
  plot_df <- plot_df %>%
    mutate(taskId = factor(taskId, levels = rev(sort(unique(taskId)))))
  
  # ---------------------------------------------------------------------------
  # 图 1：p1 = x(t) + min/max 阈值线（按 taskId 分面，coord_flip 让时间竖向/横向互换）
  # ---------------------------------------------------------------------------
  p1 <- ggplot2::ggplot(plot_df, ggplot2::aes(x = .data[[t_col]], y = .data[["x"]])) +
    ggplot2::geom_line() +  # 画 x(t) 时间序列
    ggplot2::geom_hline(yintercept = minPre_s, linetype = "dashed", color = "red") + # min 阈值线
    ggplot2::geom_hline(yintercept = maxPre_s, linetype = "dashed", color = "red") + # max 阈值线
    ggplot2::labs(
      x = "time",
      y = "x",
      # 注意：这里 title 写的是 z(t)... 但图实际是 x(t)；如需更准确可改成 "x(t) ..."
      title = sprintf("z(t) | z95=%.3f headroom=%.3f", z95, headroom)
    ) +
    coord_flip() +  # 交换 x/y 轴：方便把时间轴变成纵向、每个 task 像条带
    ggplot2::facet_grid(taskId ~ ., scales = "free_y", switch = "y") + # taskId 纵向分面，strip 左侧
    ggplot2::theme(
      strip.placement = "outside",  # strip 放到图外侧（左侧）
      strip.text.y.left = ggplot2::element_text(angle = 0) # strip 文字不旋转
    )
  
  # ---- 可选：反向 p1 的横向轴（因为 coord_flip 后，横向轴对应 y= x 的尺度）----
  # 你用 scale_y_reverse() 来反向：这是因为 coord_flip() 后 x 与 y 的 scale 会对调。
  # 如果你希望“右侧从 0 开始向左增大”，反向通常是合适的。
  if (flip_p1) {
    p1 <- p1 + ggplot2::scale_y_reverse()
  }
  
  # ---------------------------------------------------------------------------
  # 图 2：p2 = z(t) + 0/1 阈值线（按 taskId 分面）
  # ---------------------------------------------------------------------------
  p2 <- ggplot2::ggplot(plot_df, ggplot2::aes(x = .data[[t_col]], y = .data[["z"]])) +
    ggplot2::geom_line() +  # 画 z(t)
    ggplot2::geom_hline(yintercept = c(0, 1), linetype = "dashed", color = "red") + # z=0 / z=1 线
    ggplot2::coord_cartesian(ylim = z_ylim) + # 限制 y 轴显示范围（不裁剪数据，仅显示）
    ggplot2::facet_wrap(. ~ taskId, scales = "free_x", nrow = 1) + # 将 taskId 横向排成一行
    ggplot2::labs(
      x = "time",
      y = "z",
      title = sprintf("z(t) | z95=%.3f z99=%.3f p(z>0.9)=%.3f headroom=%.3f",
                      z95, z99, p_top90, headroom)
    )
  
  # ---------------------------------------------------------------------------
  # 图 3：p_unload = 在 z(t) 上高亮卸载区间（x <= unload_thr）
  # ---------------------------------------------------------------------------
  tmp <- plot_df                    # 复制一份，避免直接污染 plot_df
  tmp$unload <- tmp$x <= unload_thr # unload 标记：TRUE 表示卸载
  
  # 用 rle 找连续 TRUE 区间（连续卸载段）
  r <- rle(tmp$unload)
  ends <- cumsum(r$lengths)         # 每段的结束索引
  starts <- ends - r$lengths + 1    # 每段的起始索引
  unload_runs <- which(r$values)    # 哪些段是 TRUE（卸载段）
  
  # 把卸载段转换成 xmin/xmax 区间，用于 geom_rect 背景高亮
  unload_intervals <- if (length(unload_runs) > 0) {
    data.frame(
      xmin = tmp[[t_col]][starts[unload_runs]],
      xmax = tmp[[t_col]][ends[unload_runs]]
    )
  } else {
    # 没有卸载段时，返回空 data.frame，geom_rect 不会画任何东西
    data.frame(xmin = numeric(0), xmax = numeric(0))
  }
  
  # 画图：先画卸载背景 rect，再画 z(t) 曲线
  p_unload <- ggplot2::ggplot(tmp, ggplot2::aes(x = .data[[t_col]], y = .data[["z"]])) +
    ggplot2::geom_rect(
      data = unload_intervals,
      ggplot2::aes(xmin = .data[["xmin"]], xmax = .data[["xmax"]], ymin = -Inf, ymax = Inf),
      inherit.aes = FALSE, alpha = 0.15 # alpha 控制高亮透明度
    ) +
    ggplot2::geom_line() +
    ggplot2::geom_hline(yintercept = c(0, 1), linetype = "dashed", color = "red") +
    ggplot2::coord_cartesian(ylim = z_ylim) +
    ggplot2::facet_wrap(. ~ taskId, scales = "free_x", nrow = 1) +
    ggplot2::labs(
      title = sprintf("z(t) with unload intervals (x <= %s)", unload_thr),
      x = "time",
      y = "z"
    )
  
  # ---------------------------------------------------------------------------
  # 图 4：p_hist = z 的分布直方图 + 关键竖线（z95/z99/0.9/1.0）
  # ---------------------------------------------------------------------------
  vlines <- data.frame(
    x = c(z95, z99, 0.9, 1.0),      # 竖线位置
    lab = c("z95", "z99", "0.9", "1.0") # 竖线标签
  )
  
  p_hist <- ggplot2::ggplot(plot_df, ggplot2::aes(x = .data[["z"]])) +
    ggplot2::geom_histogram(bins = bins) + # z 的直方图
    ggplot2::geom_vline(
      data = vlines,
      ggplot2::aes(xintercept = .data[["x"]]),
      linetype = "dashed"
    ) +
    ggplot2::geom_text(
      data = vlines,
      ggplot2::aes(x = .data[["x"]], y = Inf, label = .data[["lab"]]),
      vjust = 1.2, angle = 90, inherit.aes = FALSE
    ) +
    ggplot2::coord_cartesian(xlim = z_xlim_hist) + # 只显示指定 z 范围
    ggplot2::labs(
      title = "Distribution of z (maxPre reachability)",
      x = "z",
      y = "count"
    )
  
  # ---------------------------------------------------------------------------
  # 可选：用 patchwork 拼版（2x2）
  # 左上 p1（x(t) + 阈值），右上 p2（z(t)）
  # 左下 p_hist（z 分布），右下 p_unload（卸载高亮）
  # ---------------------------------------------------------------------------
  panel <- NULL
  if (make_panel) {
    panel <- (p1 / p2) | (p_hist / p_unload)
  }
  
  # ---------------------------------------------------------------------------
  # 返回：统计量 + 各单图 + 拼版图
  # ---------------------------------------------------------------------------
  list(
    stats = stats_out,
    p1 = p1,
    p2 = p2,
    p_unload = p_unload,
    p_hist = p_hist,
    panel = panel
  )
  
  # 如果你只想返回 p1，可改为：return(p1)
}


# ------------------------------------------------------------------------------
# ac_game_make_qc_figs()
# 函数说明：
#   这是一个“从 AC 游戏三张 csv 输入 -> 生成左右脚轨迹图 + 压力QC图 + winner占比图，并保存 PNG”的总控函数。
#
# 主要输入（你要求的 4 个）：
#   1) AC.game.setting.path  : game setting CSV 路径（含校准阈值等）
#   2) AC.task.summary.path  : task summary CSV 路径（含每个 task 起始时间、理想区间、是否抓到苹果等）
#   3) AC.frame.records.path : frame records CSV 路径（每帧 carPositionX、carStatus、压力传感器读数等）
#   4) test.id               : 用于图标题与文件标记的测试编号/受试者编号
#
# 依赖：
#   - dplyr, ggplot2, ggnewscale, cowplot
#   - 以及你已经写好的两个函数：
#       (A) qc_plot_from_AC_df(plot_df, ...)
#       (B) winner_qc_plots(df, ...)
#   - 以及你环境中已经定义好的图形参数/文字变量，例如：
#       task1.text, figure.inserted.text.font.size, line.size, point.size,
#       position.figure.apples.colorlegends, position.figure.car.colorlegends,
#       position.figure.middle.line, position.figure.ideal.area,
#       position.figure.title, position.figure.car.colorlab,
#       position.figure.xlab, position.figure.ylab,
#       font.size.default, font.size.title
#
# 输出：
#   - 返回一个 list，包含关键中间数据与所有 ggplot 对象（便于你在外部继续组合/调试）
#   - 同时在 fig.data.path 下保存三张图片：AC_QC_1.png / AC_QC_2.png / AC_QC_3.png
#
# 注意：
#   - 本函数假设 fig.data.path 在外部已存在且可写（也可在参数里传入 save_dir）。
#   - 本函数默认只取 taskId 1~14（与你原代码一致）。
# ------------------------------------------------------------------------------

ac_game_make_qc_figs <- function(AC.game.setting.path,
                                 AC.task.summary.path,
                                 AC.frame.records.path,
                                 test.id,
                                 fig.data.path,                 # ✅ 保存目录（你原代码里用 fig.data.path）
                                 taskId_max = 14,               # ✅ 默认只保留 1~14
                                 timestamp_pad_ratio = 1.1,     # ✅ t_max = ratio * timestamp.max
                                 flip_L_p1 = TRUE,              # ✅ 左脚 p1 是否反向（与你原逻辑一致）
                                 flip_R_p1 = FALSE,             # ✅ 右脚 p1 是否反向
                                 save_png = TRUE,               # ✅ 是否保存图片
                                 dpi = 300,                     # ✅ 图片 dpi
                                 width_12 = 22, height_12 = 12, # ✅ AC_QC_1/2 输出尺寸
                                 width_3 = 22, height_3 = 22    # ✅ AC_QC_3 输出尺寸
) {
  
  # ---------------------------------------------------------------------------
  # 0) 依赖包检查（缺包直接停止，避免运行到一半才报错）
  # ---------------------------------------------------------------------------
  if (!requireNamespace("dplyr", quietly = TRUE)) stop("Need package: dplyr")
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("Need package: ggplot2")
  if (!requireNamespace("ggnewscale", quietly = TRUE)) stop("Need package: ggnewscale")
  if (!requireNamespace("cowplot", quietly = TRUE)) stop("Need package: cowplot")
  
  # 将命名空间里的函数引用出来（可读性更强）
  `%>%` <- dplyr::`%>%`
  
  # ---------------------------------------------------------------------------
  # 1) 读取三张表：game setting / task summary / frame records
  # ---------------------------------------------------------------------------
  table.game.setting  <- utils::read.csv(AC.game.setting.path,  header = TRUE, sep = ",")
  table.task.summary  <- utils::read.csv(AC.task.summary.path,  header = TRUE, sep = ",")
  table.frame.records <- utils::read.csv(AC.frame.records.path, header = TRUE, sep = ",")
  
  # ---------------------------------------------------------------------------
  # 2) 统一 taskId 列名（原数据可能第一列不是 taskId 的名字）
  # ---------------------------------------------------------------------------
  names(table.task.summary)[1]  <- "taskId"
  names(table.frame.records)[1] <- "taskId"
  
  # ---------------------------------------------------------------------------
  # 3) 时间归一化：把整个游戏时间轴从 0 开始
  #    取第一个 task 的 timeStampTaskStart 作为游戏开始时间
  # ---------------------------------------------------------------------------
  game.start.time <- table.task.summary$timeStampTaskStart[1]
  
  # task summary 的 task start 时间减去游戏开始时间
  table.task.summary <- table.task.summary %>%
    dplyr::mutate(timeStampTaskStart = timeStampTaskStart - game.start.time)
  
  # frame records 的每帧 timeStamp 同样减去游戏开始时间
  table.frame.records <- table.frame.records %>%
    dplyr::mutate(timeStamp = timeStamp - game.start.time)
  
  # ---------------------------------------------------------------------------
  # 4) 构造 task_anno：为每个 task 预先计算“背景矩形/ideal area/编号位置”等
  # ---------------------------------------------------------------------------
  task_anno <- table.task.summary %>%
    dplyr::mutate(
      # 每个 task 的开始时间（相对 0）
      task_start = timeStampTaskStart,
      
      # task_end：理想区域显示的结束（start + 苹果下落允许最大时间）
      task_end   = timeStampTaskStart + maxAllowedTimeAppleFalls,
      
      # next_start：下一个 task 的开始，用于画每个 task 的背景分段
      # 最后一个 task 没有 next_start，就用最后 start + 10 秒兜底
      next_start = dplyr::lead(timeStampTaskStart, default = timeStampTaskStart[dplyr::n()] + 10),
      
      # label_t：任务编号放置在 start/end 的中点
      label_t    = (task_start + task_end) / 2,
      
      # label_y：第一个任务编号稍微高一点（与你原逻辑一致）
      label_y    = ifelse(dplyr::row_number() == 1, -8.5, -9),
      
      # label_txt：第一个 task 显示 task1.text，其余显示行号
      label_txt  = ifelse(dplyr::row_number() == 1, task1.text, as.character(dplyr::row_number()))
    )
  
  # ---------------------------------------------------------------------------
  # 5) 苹果是否抓到：提取 taskId 与 appleIsCaught，并给每个 task 配 label 时间
  # ---------------------------------------------------------------------------
  collected.apples.table <- table.task.summary %>%
    dplyr::transmute(taskId, appleIsCaught) %>%
    dplyr::mutate(task.label.times = task_anno$label_t)
  
  # 统计抓到/总数，用于 legend 标题
  caught.apples.number <- sum(collected.apples.table$appleIsCaught == "True", na.rm = TRUE)
  total.apples.number  <- nrow(collected.apples.table)
  
  # 例如：Apple was caught? 10/14
  position.figure.apples.colorlab <- paste0("Apple was caught? ",
                                            caught.apples.number, "/", total.apples.number)
  
  # frame records 的最大时间，用于设定 x 轴上限
  timestamp.max <- max(table.frame.records$timeStamp, na.rm = TRUE)
  
  # ---------------------------------------------------------------------------
  # 6) 按左右脚分割（与你定义一致：奇数 taskId 为左脚，偶数 taskId 为右脚）
  # ---------------------------------------------------------------------------
  task_anno <- task_anno %>%
    dplyr::mutate(foot = ifelse(taskId %% 2 == 1, "L", "R"))
  
  collected.apples.table <- collected.apples.table %>%
    dplyr::mutate(foot = ifelse(taskId %% 2 == 1, "L", "R"))
  
  frame_L <- table.frame.records %>% dplyr::filter(taskId %% 2 == 1)
  frame_R <- table.frame.records %>% dplyr::filter(taskId %% 2 == 0)
  
  task_L <- task_anno %>% dplyr::filter(taskId %% 2 == 1)
  task_R <- task_anno %>% dplyr::filter(taskId %% 2 == 0)
  
  apple_L <- collected.apples.table %>% dplyr::filter(taskId %% 2 == 1)
  apple_R <- collected.apples.table %>% dplyr::filter(taskId %% 2 == 0)
  
  # ---------------------------------------------------------------------------
  # 7) 工具函数：为左右脚分别生成 “Apple was caught? a/b” 的 legend 标题
  # ---------------------------------------------------------------------------
  lab_apples <- function(df_apples) {
    caught <- sum(df_apples$appleIsCaught == "True", na.rm = TRUE)
    total  <- nrow(df_apples)
    paste0("Apple was caught? ", caught, "/", total)
  }
  apples_lab_L <- lab_apples(apple_L)
  apples_lab_R <- lab_apples(apple_R)
  
  # 时间上限（多留一点空白，避免最后任务/注释被挤）
  t_max_L <- timestamp_pad_ratio * timestamp.max
  t_max_R <- timestamp_pad_ratio * timestamp.max
  
  # ---------------------------------------------------------------------------
  # 8) 生成左脚轨迹图：position.figure.left
  #    逻辑与你原代码一致：背景矩形 + ideal area + 任务编号 + 苹果点 + 轨迹线/状态点
  # ---------------------------------------------------------------------------
  position.figure.left <- ggplot2::ggplot(frame_L, ggplot2::aes(x = timeStamp, y = carPositionX)) +
    
    # (A) 每个任务的背景区间（浅色大矩形）
    ggplot2::geom_rect(
      data = task_L,
      ggplot2::aes(xmin = task_start, xmax = next_start, ymin = -10, ymax = 1),
      inherit.aes = FALSE,
      alpha = .6, fill = "#CFD8DC", color = "white"
    ) +
    
    # (B) 每个任务的 ideal area（深一点的矩形）
    ggplot2::geom_rect(
      data = task_L,
      ggplot2::aes(xmin = task_start, xmax = task_end,
                   ymin = leftBoundOfIdealArea, ymax = rightBoundOfIdealArea),
      inherit.aes = FALSE,
      alpha = .6, fill = "#90A4AE"
    ) +
    
    # (C) 任务编号文字（左脚把 y 稍微上移一点）
    ggplot2::geom_text(
      data = task_L,
      ggplot2::aes(x = label_t, y = label_y + 1, label = label_txt),
      inherit.aes = FALSE,
      size = figure.inserted.text.font.size
    ) +
    
    # (D) 苹果抓到与否的圆点（第一套 color scale）
    ggplot2::geom_point(
      data = apple_L,
      ggplot2::aes(x = task.label.times, y = -9, color = factor(appleIsCaught)),
      inherit.aes = FALSE,
      size = 5
    ) +
    ggplot2::scale_color_manual(
      values = c("#FF1744", "#616161"),
      breaks = c("True", "False"),
      limits = c("True", "False"),
      labels = position.figure.apples.colorlegends
    ) +
    ggplot2::labs(color = apples_lab_L) +
    
    # 重置颜色标度，后面 carStatus 用第二套图例
    ggnewscale::new_scale_color() +
    
    # (E) 轨迹线 + carStatus 散点（第二套 color scale）
    ggplot2::geom_line(linewidth = line.size) +
    ggplot2::geom_point(ggplot2::aes(color = carStatus), size = point.size) +
    ggplot2::scale_color_discrete(
      breaks = c("Reacting", "Ideal_Pressure", "Below_Ideal_Pre", "Over_Ideal_Pre"),
      limits = c("Reacting", "Ideal_Pressure", "Below_Ideal_Pre", "Over_Ideal_Pre"),
      labels = position.figure.car.colorlegends
    ) +
    
    # (F) 坐标范围与翻转
    ggplot2::scale_x_continuous(limits = c(-5, t_max_L)) +
    ggplot2::scale_y_continuous(limits = c(-10, 1), breaks = c(-7.5, -5, -2.5, 0, 1)) +
    ggplot2::coord_flip() +
    
    # (G) 图内文字注释
    ggplot2::annotate("text", x = -4, y = 0,
                      label = position.figure.middle.line,
                      size = figure.inserted.text.font.size) +
    ggplot2::annotate("text",
                      x = task_L$label_t[1], y = -2.5,
                      label = position.figure.ideal.area,
                      size = figure.inserted.text.font.size) +
    
    # (H) 标题、坐标轴与主题
    ggplot2::labs(title = paste(position.figure.title, test.id, "(Left)"),
                  color = position.figure.car.colorlab) +
    ggplot2::xlab(position.figure.xlab) +
    ggplot2::ylab(position.figure.ylab) +
    ggplot2::theme(
      text = ggplot2::element_text(size = font.size.default),
      plot.title = ggplot2::element_text(hjust = 0.5, size = font.size.title, face = "bold"),
      axis.title.y = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(size = font.size.default),
      legend.position = c(0.5, .99),
      legend.justification = c("center", "top"),
      legend.box.just = "right",
      legend.direction = "horizontal"
    )
  
  # ---------------------------------------------------------------------------
  # 9) 生成右脚轨迹图：position.figure.right（与你原逻辑一致，只是 y 轴范围/注释位置不同）
  # ---------------------------------------------------------------------------
  position.figure.right <- ggplot2::ggplot(frame_R, ggplot2::aes(x = timeStamp, y = carPositionX)) +
    
    ggplot2::geom_rect(
      data = task_R,
      ggplot2::aes(xmin = task_start, xmax = next_start, ymin = -1, ymax = 10),
      inherit.aes = FALSE,
      alpha = .6, fill = "#CFD8DC", color = "white"
    ) +
    ggplot2::geom_rect(
      data = task_R,
      ggplot2::aes(xmin = task_start, xmax = task_end,
                   ymin = leftBoundOfIdealArea, ymax = rightBoundOfIdealArea),
      inherit.aes = FALSE,
      alpha = .6, fill = "#90A4AE"
    ) +
    ggplot2::geom_text(
      data = task_R,
      ggplot2::aes(x = label_t, y = -label_y - 1, label = label_txt),
      inherit.aes = FALSE,
      size = figure.inserted.text.font.size
    ) +
    
    ggplot2::geom_point(
      data = apple_R,
      ggplot2::aes(x = task.label.times, y = 9, color = factor(appleIsCaught)),
      inherit.aes = FALSE,
      size = 5
    ) +
    ggplot2::scale_color_manual(
      values = c("#FF1744", "#616161"),
      breaks = c("True", "False"),
      limits = c("True", "False"),
      labels = position.figure.apples.colorlegends
    ) +
    ggplot2::labs(color = apples_lab_R) +
    ggnewscale::new_scale_color() +
    
    ggplot2::geom_line(linewidth = line.size) +
    ggplot2::geom_point(ggplot2::aes(color = carStatus), size = point.size) +
    ggplot2::scale_color_discrete(
      breaks = c("Reacting", "Ideal_Pressure", "Below_Ideal_Pre", "Over_Ideal_Pre"),
      limits = c("Reacting", "Ideal_Pressure", "Below_Ideal_Pre", "Over_Ideal_Pre"),
      labels = position.figure.car.colorlegends
    ) +
    
    ggplot2::scale_x_continuous(limits = c(-5, t_max_R)) +
    ggplot2::scale_y_continuous(limits = c(-1, 10), breaks = c(-1, 0, 2.5, 5, 7.5)) +
    ggplot2::coord_flip() +
    
    ggplot2::annotate("text", x = -4, y = 0,
                      label = position.figure.middle.line,
                      size = figure.inserted.text.font.size) +
    ggplot2::annotate("text",
                      x = task_R$label_t[1], y = 2.5,
                      label = position.figure.ideal.area,
                      size = figure.inserted.text.font.size) +
    
    ggplot2::labs(title = paste(position.figure.title, test.id, "(Right)"),
                  color = position.figure.car.colorlab) +
    ggplot2::xlab(position.figure.xlab) +
    ggplot2::ylab(position.figure.ylab) +
    ggplot2::theme(
      text = ggplot2::element_text(size = font.size.default),
      plot.title = ggplot2::element_text(hjust = 0.5, size = font.size.title, face = "bold"),
      axis.title.y = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(size = font.size.default),
      legend.position = c(0.5, .99),
      legend.justification = c("center", "top"),
      legend.box.just = "right",
      legend.direction = "horizontal"
    )
  
  # ---------------------------------------------------------------------------
  # 10) 将 game setting 中的校准阈值列挑出来，并拼到每一帧记录上（AC.merge.df）
  # ---------------------------------------------------------------------------
  calib.vars.name <- c("leftMtkMinPre", "leftMtkMaxPre", "leftCalMinPre", "leftCalMaxPre",
                       "rightMtkMinPre", "rightMtkMaxPre", "rightCalMinPre", "rightCalMaxPre")
  
  AC.thres.df <- subset(table.game.setting, select = c(calib.vars.name))
  names(AC.thres.df) <- paste0("Thres.", names(AC.thres.df))
  
  # 添加数据源信息（与你原代码一致）
  AC.thres.df$Path <- fig.data.path
  AC.thres.df$Game <- "AC"
  
  # 将阈值表按帧重复（每帧都带相同阈值列），再 cbind 到 frame records 上
  AC.fr.df <- table.frame.records
  AC.merge.df <- cbind(AC.thres.df[rep(1, nrow(AC.fr.df)), , drop = FALSE], AC.fr.df)
  
  # 只保留 taskId 1..taskId_max（与你原逻辑一致：>0 & <=14）
  AC.merge.df.L <- subset(AC.merge.df, taskId %% 2 == 1 & taskId > 0 & taskId <= taskId_max)
  AC.merge.df.R <- subset(AC.merge.df, taskId %% 2 == 0 & taskId > 0 & taskId <= taskId_max)
  
  # ---------------------------------------------------------------------------
  # 11) 生成左右脚压力 plot_df（用于 qc_plot_from_AC_df）
  #     注意：这里直接构造 x/minPre/maxPre/denom/z/zc（全部在 x 域）
  # ---------------------------------------------------------------------------
  AC_pre_L_plot_df <- AC.merge.df.L %>%
    dplyr::transmute(
      taskId = taskId,
      t = timeStamp,
      pre_met = pmin(leftMet1Pre, leftMet3Pre, leftMet5Pre, leftHalluxPre, leftToesPre, na.rm = TRUE),
      minPre_raw = Thres.leftMtkMinPre,
      maxPre_raw = Thres.leftMtkMaxPre
    ) %>%
    dplyr::mutate(
      x = 4096 - pre_met,
      minPre = 4096 - minPre_raw,
      maxPre = 4096 - maxPre_raw,
      denom = maxPre - minPre,
      z = (x - minPre) / denom,
      zc = pmin(1, pmax(0, z))
    ) %>%
    dplyr::arrange(t)
  
  AC_pre_R_plot_df <- AC.merge.df.R %>%
    dplyr::transmute(
      taskId = taskId,
      t = timeStamp,
      pre_met = pmin(rightMet1Pre, rightMet3Pre, rightMet5Pre, rightHalluxPre, rightToesPre, na.rm = TRUE),
      minPre_raw = Thres.rightMtkMinPre,
      maxPre_raw = Thres.rightMtkMaxPre
    ) %>%
    dplyr::mutate(
      x = 4096 - pre_met,
      minPre = 4096 - minPre_raw,
      maxPre = 4096 - maxPre_raw,
      denom = maxPre - minPre,
      z = (x - minPre) / denom,
      zc = pmin(1, pmax(0, z))
    ) %>%
    dplyr::arrange(t)
  
  # ---------------------------------------------------------------------------
  # 12) 运行 QC 作图函数（你之前封装好的 qc_plot_from_AC_df）
  # ---------------------------------------------------------------------------
  AC_L_QC_results <- qc_plot_from_AC_df(AC_pre_L_plot_df, make_panel = FALSE, flip_p1 = flip_L_p1)
  AC_R_QC_results <- qc_plot_from_AC_df(AC_pre_R_plot_df, make_panel = FALSE, flip_p1 = flip_R_p1)
  
  # ---------------------------------------------------------------------------
  # 13) 拼图与保存：AC_QC_1（四图横排：左QC p1 + left pos + right pos + 右QC p1）
  # ---------------------------------------------------------------------------
  AC_QC_1 <- cowplot::plot_grid(
    AC_L_QC_results$p1,
    position.figure.left,
    position.figure.right,
    AC_R_QC_results$p1,
    nrow = 1,
    rel_widths = c(1, 1, 1, 1)
  )
  
  if (isTRUE(save_png)) {
    ggplot2::ggsave(
      filename = paste0(fig.data.path, "/AC_QC_1.png"),
      plot = AC_QC_1,
      width = width_12, height = height_12, dpi = dpi, bg = "white"
    )
  }
  
  # ---------------------------------------------------------------------------
  # 14) 拼图与保存：AC_QC_2（3 行：z(t)、unload、hist 的左右对照）
  # ---------------------------------------------------------------------------
  AC_QC_2 <- cowplot::plot_grid(
    AC_L_QC_results$p2,        AC_R_QC_results$p2,
    AC_L_QC_results$p_unload,  AC_R_QC_results$p_unload,
    AC_L_QC_results$p_hist,    AC_R_QC_results$p_hist,
    nrow = 3,
    rel_widths = c(1, 1),
    rel_heights = c(1, 1, 1)
  )
  
  if (isTRUE(save_png)) {
    ggplot2::ggsave(
      filename = paste0(fig.data.path, "/AC_QC_2.png"),
      plot = AC_QC_2,
      width = width_12, height = height_12, dpi = dpi, bg = "white"
    )
  }
  
  # ---------------------------------------------------------------------------
  # 15) 运行 winner 占比函数（你之前封装好的 winner_qc_plots）
  # ---------------------------------------------------------------------------
  out.L <- winner_qc_plots(
    df = AC.merge.df.L,
    t_col = "timeStamp",
    task_col = "taskId",
    sensor_cols = c("leftMet1Pre","leftMet3Pre","leftMet5Pre","leftHalluxPre","leftToesPre"),
    labels = c("Met1","Met3","Met5","Hallux","Toes"),
    flip_const = 4096,
    facet_by_task = TRUE,
    make_pie = TRUE
  )
  
  out.R <- winner_qc_plots(
    df = AC.merge.df.R,
    t_col = "timeStamp",
    task_col = "taskId",
    sensor_cols = c("rightMet1Pre","rightMet3Pre","rightMet5Pre","rightHalluxPre","rightToesPre"),
    labels = c("Met1","Met3","Met5","Hallux","Toes"),
    flip_const = 4096,
    facet_by_task = TRUE,
    make_pie = TRUE
  )
  
  # ---------------------------------------------------------------------------
  # 16) 拼图与保存：AC_QC_3（占比条形/饼图/条纹图的左右对照）
  # ---------------------------------------------------------------------------
  AC_QC_3 <- cowplot::plot_grid(
    out.L$p_prop_bar, out.R$p_prop_bar,
    out.L$p_prop_pie, out.R$p_prop_pie,
    out.L$p_stripe,   out.R$p_stripe,
    ncol = 2,
    nrow = 3,
    rel_widths = c(1, 1),
    rel_heights = c(1, 1, 1)
  )
  
  if (isTRUE(save_png)) {
    ggplot2::ggsave(
      filename = paste0(fig.data.path, "/AC_QC_3.png"),
      plot = AC_QC_3,
      width = width_3, height = height_3, dpi = dpi, bg = "white"
    )
  }
  
  # ---------------------------------------------------------------------------
  # 17) 返回：把你后续可能会用到的对象全部打包返回，方便调试/二次组合
  # ---------------------------------------------------------------------------
  return(list(
    # 原始表
    table.game.setting  = table.game.setting,
    table.task.summary  = table.task.summary,
    table.frame.records = table.frame.records,
    
    # 合并后的帧级数据
    AC.merge.df   = AC.merge.df,
    AC.merge.df.L = AC.merge.df.L,
    AC.merge.df.R = AC.merge.df.R,
    
    # 压力 plot_df
    AC_pre_L_plot_df = AC_pre_L_plot_df,
    AC_pre_R_plot_df = AC_pre_R_plot_df,
    
    # QC 结果（图 + 统计）
    AC_L_QC_results = AC_L_QC_results,
    AC_R_QC_results = AC_R_QC_results,
    
    # winner 结果（图 + 数据）
    out.L = out.L,
    out.R = out.R,
    
    # 轨迹图（左右脚）
    position.figure.left  = position.figure.left,
    position.figure.right = position.figure.right,
    
    # 拼图
    AC_QC_1 = AC_QC_1,
    AC_QC_2 = AC_QC_2,
    AC_QC_3 = AC_QC_3
  ))
}












