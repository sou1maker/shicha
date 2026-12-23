# Native PowerPoint charts generated in R. Coordinates are points on a 960 x 540 slide.
xml <- function(...) paste0(..., collapse = "")
tagtext <- function(x) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", x, fixed = TRUE), fixed = TRUE), fixed = TRUE)
num <- function(x) sprintf("%.12g", x)
paint <- function(col) paste0('<a:solidFill><a:srgbClr val="', col, '"/></a:solidFill>')
stroke <- function(col, width = 1, dashed = FALSE) {
  if (is.null(col)) return('<a:ln><a:noFill/></a:ln>')
  xml('<a:ln w="', round(width * 12700), '" cap="rnd">', paint(col),
      if (dashed) '<a:prstDash val="dash"/>' else '', '</a:ln>')
}

chart_axis <- function(id, axis, range = NULL, category = FALSE) {
  tag <- if (category) "catAx" else "valAx"
  limits <- if (is.null(range)) "" else xml('<c:max val="', num(range[2]), '"/><c:min val="', num(range[1]), '"/>')
  xml('<c:', tag, '><c:axId val="', id, '"/><c:scaling><c:orientation val="minMax"/>',
      limits, '</c:scaling><c:delete val="1"/><c:axPos val="', axis, '"/>',
      '<c:majorTickMark val="none"/><c:minorTickMark val="none"/><c:tickLblPos val="none"/>',
      '<c:crossAx val="', 3L - id, '"/><c:crosses val="min"/>',
      if (category) '<c:auto val="1"/><c:lblAlgn val="ctr"/><c:lblOffset val="100"/>' else '',
      '</c:', tag, '>')
}

plot_xml <- function(body, axes) {
  xml('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
      '<c:chartSpace xmlns:c="http://schemas.openxmlformats.org/drawingml/2006/chart" ',
      'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ',
      'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships">',
      '<c:lang val="zh-CN"/><c:roundedCorners val="0"/>',
      '<c:chart><c:autoTitleDeleted val="1"/><c:plotArea>',
      '<c:layout><c:manualLayout><c:layoutTarget val="inner"/><c:xMode val="factor"/><c:yMode val="factor"/>',
      '<c:wMode val="factor"/><c:hMode val="factor"/><c:x val="0"/><c:y val="0"/><c:w val="1"/><c:h val="1"/>',
      '</c:manualLayout></c:layout>', body, axes,
      '<c:spPr><a:noFill/>', stroke(NULL), '</c:spPr></c:plotArea>',
      '<c:plotVisOnly val="1"/><c:dispBlanksAs val="gap"/><c:showDLblsOverMax val="0"/></c:chart>',
      '<c:spPr><a:noFill/>', stroke(NULL), '</c:spPr>',
      '<c:txPr><a:bodyPr/><a:lstStyle/><a:p><a:pPr><a:defRPr>',
      '<a:latin typeface="Times New Roman"/><a:ea typeface="Microsoft YaHei"/>',
      '</a:defRPr></a:pPr><a:endParaRPr lang="zh-CN"/></a:p></c:txPr>',
      '<c:externalData r:id="rId1"><c:autoUpdate val="0"/></c:externalData></c:chartSpace>')
}

chart_ref <- function(tag, col, values) {
  n <- length(values)
  txt <- is.character(values)
  type <- if (txt) "str" else "num"
  addr <- sprintf("Sheet1!$%s$2:$%s$%d", LETTERS[col], LETTERS[col], n + 1L)
  data <- if (txt) tagtext(values) else num(values)
  points <- paste0('<c:pt idx="', seq_len(n) - 1L, '"><c:v>', data, '</c:v></c:pt>', collapse = '')
  xml('<c:', tag, '><c:', type, 'Ref><c:f>', addr, '</c:f><c:', type, 'Cache>',
      if (!txt) '<c:formatCode>General</c:formatCode>' else '',
      '<c:ptCount val="', n, '"/>', points, '</c:', type, 'Cache></c:', type, 'Ref></c:', tag, '>')
}

id_tags <- '<c:axId val="1"/><c:axId val="2"/>'
series_start <- function(i, name) {
  xml('<c:ser><c:idx val="', i - 1L, '"/><c:order val="', i - 1L,
      '"/><c:tx><c:v>', tagtext(name), '</c:v></c:tx>')
}

xy_chart <- function(name, x, y, w, h, xlim, ylim, series) {
  cols <- list()
  parts <- character(length(series))
  for (i in seq_along(series)) {
    s <- series[[i]]
    j <- length(cols) + 1L
    stopifnot(length(s$x) == length(s$y), all(is.finite(c(s$x, s$y))), j < 26)
    cols[[j]] <- list(header = paste(s$name, "横坐标"), values = as.list(s$x))
    cols[[j + 1L]] <- list(header = paste(s$name, "纵坐标"), values = as.list(s$y))
    marker <- if (is.null(s$dot)) '<c:marker><c:symbol val="none"/></c:marker>' else
      xml('<c:marker><c:symbol val="circle"/><c:size val="', s$size, '"/><c:spPr>',
          paint(s$dot), stroke(s$dot, .5), '</c:spPr></c:marker>')
    parts[i] <- xml(series_start(i, s$name), '<c:spPr>', stroke(s$line, s$lwd, s$dash),
                    '</c:spPr>', marker, chart_ref("xVal", j, s$x), chart_ref("yVal", j + 1L, s$y),
                    '<c:smooth val="0"/></c:ser>')
  }
  body <- xml('<c:scatterChart><c:scatterStyle val="lineMarker"/><c:varyColors val="0"/>',
              xml(parts), id_tags, '</c:scatterChart>')
  chart <- plot_xml(body, xml(chart_axis(1, "b", xlim), chart_axis(2, "l", ylim)))
  obj("chart", name, x, y, w, h, content = chart, cols = cols)
}

seg <- function(name, x, y, colour, lwd = 2, dash = FALSE) {
  list(name = name, x = x, y = y, line = colour, lwd = lwd, dash = dash)
}

dot <- function(name, x, y, colour, size = 12L) {
  list(name = name, x = x, y = y, dot = colour, size = size)
}

# Horizontal bar chart (single or stacked)
bar_chart <- function(name, x, y, w, h, categories, values, colours, xmax, gap, stacked = FALSE) {
  labels <- if (stacked) "结果" else categories
  cols <- list(list(header = "类别", values = as.list(labels)))
  rows <- if (stacked) as.list(values) else list(values)
  stopifnot(length(values) == length(colours), all(values >= 0))
  parts <- character(length(rows))
  for (i in seq_along(rows)) {
    title <- if (stacked) categories[i] else name
    cols[[i + 1L]] <- list(header = title, values = as.list(rows[[i]]))
    fills <- if (stacked) "" else xml(vapply(seq_along(colours), function(j)
      xml('<c:dPt><c:idx val="', j - 1L, '"/><c:spPr>', paint(colours[j]), stroke(NULL),
          '</c:spPr></c:dPt>'), character(1)))
    parts[i] <- xml(series_start(i, title), '<c:spPr>', paint(colours[i]), stroke(NULL),
                    '</c:spPr><c:invertIfNegative val="0"/>', fills,
                    chart_ref("cat", 1, labels), chart_ref("val", i + 1L, rows[[i]]), '</c:ser>')
  }
  body <- xml('<c:barChart><c:barDir val="bar"/><c:grouping val="',
              if (stacked) "stacked" else "clustered", '"/><c:varyColors val="0"/>',
              xml(parts), '<c:gapWidth val="', gap, '"/><c:overlap val="',
              if (stacked) 100 else 0, '"/>', id_tags, '</c:barChart>')
  obj("chart", name, x, y, w, h, content = plot_xml(body, xml(chart_axis(1, "l", category = TRUE),
      chart_axis(2, "b", c(0, xmax)))), cols = cols)
}

# Vertical column chart (single or grouped series)
col_chart <- function(name, x, y, w, h, categories, series_list, ymax, gap = 85L, overlap = -18L) {
  cols <- list(list(header = "类别", values = as.list(categories)))
  parts <- character(length(series_list))
  for (i in seq_along(series_list)) {
    s <- series_list[[i]]
    stopifnot(length(s$values) == length(categories))
    cols[[i + 1L]] <- list(header = s$name, values = as.list(s$values))
    fills <- if (length(s$colour) > 1L) xml(vapply(seq_along(s$colour), function(j)
      xml('<c:dPt><c:idx val="', j - 1L, '"/><c:spPr>', paint(s$colour[j]), stroke(NULL),
          '</c:spPr></c:dPt>'), character(1))) else ""
    parts[i] <- xml(series_start(i, s$name), '<c:spPr>', paint(s$colour[1]), stroke(NULL),
                    '</c:spPr><c:invertIfNegative val="0"/>', fills,
                    chart_ref("cat", 1, categories), chart_ref("val", i + 1L, s$values), '</c:ser>')
  }
  body <- xml('<c:barChart><c:barDir val="col"/><c:grouping val="clustered"/><c:varyColors val="0"/>',
              xml(parts), '<c:gapWidth val="', gap, '"/><c:overlap val="',
              if (length(series_list) > 1L) overlap else 0L, '"/>', id_tags, '</c:barChart>')
  obj("chart", name, x, y, w, h, content = plot_xml(body, xml(chart_axis(1, "b", category = TRUE),
      chart_axis(2, "l", c(0, ymax)))), cols = cols)
}
