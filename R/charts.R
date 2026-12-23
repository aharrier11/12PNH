# Shared chart pieces for the R-made pages (Home, Leaderboards)
suppressPackageStartupMessages({library(plotly); library(DT)})

GOOD <- "#28a745"; BAD <- "#dc3545"

# Horizontal bars, one per manager. Colors are tied to each row's own value.
hbar <- function(df, value, label, hover, xtitle, center = 0, fmt = NULL, pad = c(0.45, 0.45), color = NULL) {
  df <- df %>% mutate(.v = .data[[value]] - center) %>% arrange(.v)
  df$owner <- factor(df$owner, levels = df$owner)
  cols <- if (is.null(color)) ifelse(df$.v >= 0, GOOD, BAD) else color
  span <- max(abs(df$.v), 1e-9)
  lo <- if (min(df$.v) < 0) min(df$.v) - span * pad[1] else 0
  hi <- if (max(df$.v) > 0) max(df$.v) + span * pad[2] else span * 0.05
  plot_ly(df, x = ~.v, y = ~owner, type = "bar", orientation = "h", base = center,
          marker = list(color = cols), text = df[[label]], textposition = "outside",
          textfont = list(color = "#333"), cliponaxis = FALSE,
          hoverinfo = "text", hovertext = df[[hover]]) %>%
    layout(
      xaxis = list(title = xtitle, range = c(center + lo, center + hi), tickformat = fmt, zeroline = FALSE),
      yaxis = list(title = "", automargin = TRUE),
      shapes = list(list(type = "line", x0 = center, x1 = center, yref = "paper", y0 = 0, y1 = 1,
                         line = list(color = "#555", width = 1))),
      showlegend = FALSE, margin = list(l = 140, r = 20),
      plot_bgcolor = "rgba(0,0,0,0)", paper_bgcolor = "rgba(0,0,0,0)"
    ) %>%
    config(displayModeBar = FALSE)
}

signed <- function(x, d = 1) paste0(ifelse(x > 0, "+", ""), formatC(x, format = "f", digits = d))
pct    <- function(x, d = 1) paste0(formatC(100 * x, format = "f", digits = d), "%")
rec    <- function(w, l, t = 0) paste0(w, "-", l, ifelse(t > 0, paste0("-", t), ""))

simple_table <- function(df, n = 12, sort = NULL, dir = "desc", dom = "t", filter = "none") {
  datatable(df, rownames = FALSE, class = "stripe hover", filter = filter,
            options = list(dom = dom, pageLength = n, scrollX = TRUE,
                           order = if (is.null(sort)) list() else
                             list(list(which(names(df) == sort) - 1, dir))))
}
