fixed_colors <- c("TCHR" = blue, "Buy and hold" = "#687884",
                  "Original intraday" = "#9B672B", "Overnight" = teal,
                  "Open to close" = rust, "Matched exposure" = teal)
model_names <- c("Random walk", "AR(1)", "GARCH-M", "EGARCH")
measure_names <- c("Net" = "TCHR net", "Active" = "Relative to buy and hold",
                   "Exposure-adjusted" = "Relative to equal exposure",
                   "Confirmation increment" = "Confirmation vs same trend",
                   "Shape increment" = "Hammer vs same trigger")

esc <- function(x) htmltools::htmlEscape(enc2utf8(as.character(x)))

formatted <- function(x, digits = 2L, sign = FALSE, grouping = FALSE) {
  pattern <- paste0("%", if (sign) "+" else "", ".", digits, "f")
  out <- sprintf(pattern, x)
  if (grouping) {
    magnitude <- formatC(abs(x), format = "f", digits = digits, big.mark = ",")
    prefix <- ifelse(x < 0, "-", if (sign) "+" else "")
    out <- paste0(prefix, magnitude)
  }
  replace(out, is.na(x), "\u2014")
}

pct <- function(x, sign = FALSE, digits = 2L) {
  out <- paste0(formatted(100 * x, digits, sign), "%")
  out <- sub("^-", "\u2212", out)
  replace(out, is.na(x), "\u2014")
}

long_series <- function(d, columns) {
  do.call(rbind, lapply(names(columns), function(name) {
    data.frame(date = d$date, id = name, value = columns[[name]])
  }))
}

date_ticks <- function() {
  scale_x_date(breaks = c(fixed_start, as.Date(paste0(seq(2005L, 2025L, 5L), "-01-01"))), date_labels = "%Y")
}

fixed_diagnose_chart <- function(history) {
  d <- history$daily
  series <- long_series(d, list("Overnight" = cumsum(d$overnight_log), "Open to close" = cumsum(d$intraday_log),
                               "Buy and hold" = cumsum(d$overnight_log + d$intraday_log)))
  ggplot(series, aes(date, value, color = id)) +
    geom_hline(yintercept = 0, color = "#91A7AF", linewidth = .5) +
    geom_line(linewidth = .76) +
    scale_color_manual(values = fixed_colors, breaks = c("Buy and hold", "Overnight", "Open to close")) +
    scale_y_continuous(labels = percent_axis()) + date_ticks() +
    labs(title = "How the Hang Seng return accumulated",
         subtitle = "Overnight and open-to-close components sum to the gross buy-and-hold log return.",
         x = NULL, y = "Cumulative log return") + chart_theme()
}

fixed_equity_chart <- function(history) {
  d <- history$daily
  nav <- function(key) exp(cumsum(d[[key]]))
  columns <- list("TCHR" = nav("TCHR log"),
                  "Buy and hold" = nav("Buy and hold log"), "Original intraday" = nav("Original intraday log"))
  curves <- lapply(columns, function(x) x - 1)
  dd <- lapply(columns, function(x) x / cummax(c(1, x))[-1L] - 1)
  series <- rbind(cbind(panel = "Cumulative net return", long_series(d, curves)),
                  cbind(panel = "Drawdown", long_series(d, dd)))
  ggplot(series, aes(date, value, color = id, linetype = id)) +
    geom_hline(yintercept = 0, color = "#91A7AF", linewidth = .44) +
    geom_line(linewidth = .72) +
    facet_wrap(~panel, ncol = 1L, scales = "free_y") +
    scale_color_manual(values = fixed_colors, breaks = names(columns)) +
    scale_linetype_manual(values = setNames(c("solid", "42", "13"), names(columns)), breaks = names(columns)) +
    scale_y_continuous(labels = percent_axis()) + date_ticks() +
    labs(title = "TCHR performance and drawdown",
         subtitle = "Net values include 5 basis points per side. All portfolios start with the same capital.",
         x = NULL, y = NULL) + chart_theme()
}

fixed_fee_chart <- function(history) {
  keys <- c("TCHR", "Buy and hold", "Original intraday")
  d <- subset(history$performance, rule %in% keys)
  ggplot(d, aes(fee_bps, net, color = rule, shape = rule)) +
    geom_hline(yintercept = 0, color = "#91A7AF", linewidth = .44) +
    geom_vline(xintercept = trial_fee, color = "#91A7AF", linewidth = .44, linetype = "dashed") +
    geom_line(linewidth = .94) + geom_point(size = 2.45) +
    scale_color_manual(values = fixed_colors, breaks = keys) +
    scale_shape_manual(values = setNames(c(16, 15, 17), keys), breaks = keys) +
    scale_x_continuous(breaks = c(0, 5, 10, 20, 30)) +
    scale_y_continuous(labels = percent_axis()) +
    labs(title = "TCHR net compounding across trading-cost assumptions",
         subtitle = "Single historical window. The dashed line marks the primary cost scenario.",
         x = "One-way cost (basis points)", y = "Cumulative net return") + chart_theme()
}

fixed_forest_chart <- function(history) {
  d <- subset(history$intervals, block == 20L)
  d$label <- factor(unname(measure_names[d$metric]), levels = rev(unname(measure_names)))
  ggplot(d, aes(observed_annual_log, label)) +
    geom_vline(xintercept = 0, color = "#91A7AF", linewidth = .5, linetype = "dashed") +
    geom_segment(aes(x = low_annual_log, xend = high_annual_log, yend = label),
                 linewidth = .95, color = teal) +
    geom_point(color = teal, size = 2.55) +
    scale_x_continuous(labels = percent_axis(.1)) +
    labs(title = "Uncertainty in returns and incremental effects",
         subtitle = "95% circular block intervals. 1,999 resamples with 20-session blocks.",
         x = "Annualized log return or differential", y = NULL) + chart_theme() +
    theme(panel.grid.major.y = element_blank())
}

fixed_sim_chart <- function(models) {
  stat <- subset(models$summary, metric == "active_log")
  stat <- stat[match(model_names, stat$model), ]
  level <- sprintf("%s   |   p = %.3f", stat$model, stat$p)
  stat$panel <- factor(level, levels = level)
  d <- models$draws
  d$panel <- factor(level[match(d$model, model_names)], levels = level)
  ggplot(d, aes(active_log)) +
    geom_histogram(bins = 33L, fill = "#BDD6E1", color = "white", linewidth = .28) +
    geom_vline(xintercept = 0, linetype = "dotted", color = "#859BA5", linewidth = .43) +
    geom_vline(data = stat, aes(xintercept = observed), color = rust, linewidth = .88) +
    facet_wrap(~panel, ncol = 2L) +
    scale_x_continuous(labels = percent_axis()) +
    labs(title = "Where the TCHR active return falls in each process",
         subtitle = "500 equal-length price paths per model. Rust line: measured historical active return.",
         x = "Cumulative active log return vs buy and hold", y = "Simulated paths") + chart_theme()
}

figure_ids <- c("01-return-source", "02-value-drawdown", "03-costs", "04-effects", "05-randomness")

make_fixed_figures <- function(history, models) {
  dir.create("strategy/fixed/figures", showWarnings = FALSE)
  sizes <- c(4.55, 6.2, 4.65, 3.85, 5.55)
  charts <- list(fixed_diagnose_chart(history), fixed_equity_chart(history), fixed_fee_chart(history),
                 fixed_forest_chart(history), fixed_sim_chart(models))
  for (i in seq_along(charts)) {
    path <- file.path("strategy/fixed/figures", figure_ids[i])
    ggsave(paste0(path, ".png"), charts[[i]], device = ragg::agg_png,
           width = 10, height = sizes[i], dpi = 162, bg = "white")
  }
}

make_fixed_report <- function(history, models) {
  sel <- function(name, fee = trial_fee) {
    p <- history$performance
    d <- p[p$rule == name & p$fee_bps == fee, ]
    stopifnot(nrow(d) == 1L)
    d
  }
  q <- sel("TCHR")
  b <- sel("Buy and hold")
  d <- history$diagnostic
  mt <- subset(history$max_t, block == 20L)

  css <- paste(
    ":root{--ink:#152e3d;--muted:#536c78;--teal:#0b716b;--blue:#285d84;--line:#d8e3e4;--paper:#f8faf8}",
    "*{box-sizing:border-box}",
    "body{margin:0;background:var(--paper);color:var(--ink);font:16px/1.75 \"Segoe UI\",\"Helvetica Neue\",Arial,sans-serif}",
    ".wrap{width:min(100% - 2rem,1080px);margin:auto}",
    ".hero{background:#142f3e;color:#f3f8f8;border-bottom:5px solid #3c9287}",
    ".hero .wrap{padding:3rem 0 2rem}",
    ".kicker{color:#a7d9d2;font-weight:650}",
    "h1{font-size:clamp(2.3rem,6vw,4.4rem);line-height:1.08;margin:.7rem 0 .45rem}",
    ".subtitle{font-size:1.2rem;color:#c9dfe2;margin:0}",
    ".meta{color:#a7bdc4;margin:1rem 0 1.8rem}",
    ".cards{display:grid;grid-template-columns:repeat(3,1fr);border:1px solid #58737b;border-radius:.55rem;overflow:hidden;background:#1d3d4d}",
    ".cards div{padding:1rem 1.15rem}.cards div+div{border-left:1px solid #58737b}",
    ".cards dt{font-size:.88rem;color:#c5e0e1;font-weight:650}.cards dd{font-size:2rem;line-height:1.2;margin:.2rem 0 0;font-weight:700}",
    "nav{position:sticky;top:0;background:#fff;border-bottom:1px solid var(--line);z-index:2}",
    "nav .wrap{display:flex;gap:1.5rem;flex-wrap:wrap;padding:.7rem 0}",
    "nav a{color:var(--blue);font-weight:650;text-decoration:none}",
    "main{padding:1.4rem 0 3rem}",
    "section{border-top:1px solid var(--line);padding-top:1.5rem;margin-top:2.2rem}",
    "h2{font-size:1.8rem;margin:.1rem 0 .65rem;line-height:1.3}",
    "h3{color:var(--teal);font-size:1.2rem;margin:1.3rem 0 .35rem}",
    ".lead{font-size:1.08rem}",
    "strong{font-weight:750}",
    "figure{margin:1.2rem 0 1.4rem;border:1px solid var(--line);border-radius:.55rem;background:white;overflow:hidden}",
    "figure img{display:block;width:100%;height:auto}",
    "figcaption{padding:.55rem .8rem;color:var(--muted);font-size:.9rem;border-top:1px solid #e6eded}",
    "table{width:100%;border-collapse:collapse;background:white;margin:1rem 0 1.3rem;font-variant-numeric:tabular-nums}",
    "th,td{padding:.65rem .75rem;border-bottom:1px solid #e3ebeb;text-align:right}",
    "th:first-child,td:first-child{text-align:left}",
    "thead th{background:#e8f1f2;color:#24475a}",
    "ul{padding-left:1.4rem}",
    ".links{display:flex;gap:.8rem 1.3rem;flex-wrap:wrap;background:#e7f1ef;padding:.9rem;border-radius:.45rem}",
    ".links a{font-weight:650;color:var(--blue)}",
    "footer{border-top:1px solid var(--line);padding:1rem 0;color:var(--muted);font-size:.9rem}",
    "@media(max-width:650px){.cards{grid-template-columns:1fr}.cards div+div{border-left:0;border-top:1px solid #58737b}.hero .wrap{padding:2rem 0 1.4rem}nav{position:static}figure img{min-width:600px}.wrap{width:calc(100% - 1.2rem)}table{font-size:.9rem}}",
    collapse = "\n"
  )

  html <- c(
    "<!doctype html>",
    "<html lang=\"en\">",
    "<head>",
    "<meta charset=\"utf-8\">",
    "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
    "<title>TCHR Statistical Study | Hang Seng Index</title>",
    "<meta name=\"description\" content=\"Trend-Confirmed Hammer Reversal and four Bootstrap-style statistical validations on the Hang Seng Index.\">",
    "<style>", css, "</style>",
    "</head>",
    "<body>",
    "<header class=\"hero\">",
    "<div class=\"wrap\">",
    "<div class=\"kicker\">Hang Seng Index \u00b7 R statistical study</div>",
    "<h1>Trend-Confirmed Hammer Reversal</h1>",
    "<p class=\"subtitle\">TCHR strategy design and Bootstrap-based validation</p>",
    sprintf("<p class=\"meta\">Fixed sample: %s to %s \u00b7 %s sessions \u00b7 %s bp per side</p>",
            esc(format(d$first)), esc(format(d$last)),
            esc(formatted(d$sessions, 0L, grouping = TRUE)), esc(trial_fee)),
    "<dl class=\"cards\">",
    sprintf("<div><dt>TCHR net compound return</dt><dd>%s</dd></div>", esc(pct(q$net, sign = TRUE))),
    sprintf("<div><dt>Hang Seng buy-and-hold</dt><dd>%s</dd></div>", esc(pct(b$net, sign = TRUE))),
    sprintf("<div><dt>Net return spread</dt><dd>%s pp</dd></div>", esc(formatted(q$excess_pp, sign = TRUE))),
    "</dl>",
    "</div>",
    "</header>",
    "<nav><div class=\"wrap\"><a href=\"#strategy\">Strategy</a><a href=\"#validation\">Validation</a><a href=\"#results\">Results</a><a href=\"#reproduce\">Reproduce</a></div></nav>",
    "<main class=\"wrap\">",
    "<section id=\"summary\">",
    "<h2>Study summary</h2>",
    "<p class=\"lead\">I developed TCHR by combining a 100-day trend buffer with a hammer-line reversal setup. The close confirms the decision and the next session open executes it. I evaluate the fixed historical sample with a price-index benchmark, explicit trading-cost scenarios, and four stochastic Bootstrap checks.</p>",
    "<p>The fixed historical result is positive and exceeds the same-window Hang Seng buy-and-hold return. The statistical layer measures how often the observed result appears under calibrated return and volatility structures, then adjusts the candidate-family comparison for data selection.</p>",
    "</section>",
    "<section id=\"strategy\">",
    "<h2>Strategy definition</h2>",
    "<h3>Trend filter</h3>",
    "<p>TCHR enters when the close is at least 1% above the 100-session moving average. It exits when the close is at least 1% below the average. The buffer preserves the position between the two thresholds.</p>",
    "<h3>Hammer confirmation</h3>",
    "<p>A setup has a lower shadow longer than twice its body, an upper shadow shorter than its body, a close below the 20-session average, and a close within 4% of the 100-session support level. A close above the setup high confirms the reversal. The position is held for at most 10 sessions and exits after a close below the setup low or trend support.</p>",
    "<p>Decisions use the completed bar. Position changes execute at the next session open. The account is long-only, uses a single full-capital position, and charges 5 basis points per side in the primary result.</p>",
    "</section>",
    "<section id=\"validation\">",
    "<h2>Why the statistical layer matters</h2>",
    "<p>A historical backtest gives one realized path. I therefore generate 500 valid OHLC paths under each of four calibrated processes and rerun the complete TCHR ledger on every path.</p>",
    "<ul>",
    "<li>Random Walk Bootstrap resamples empirical daily returns.</li>",
    "<li>AR(1) Bootstrap preserves first-order return dependence.</li>",
    "<li>Student-t GARCH-M Bootstrap preserves conditional volatility and the mean equation.</li>",
    "<li>EGARCH Bootstrap preserves asymmetric volatility responses and uses the higher-likelihood converged fit.</li>",
    "</ul>",
    "<p>Each path receives the same buy-and-hold benchmark and TCHR ablations. Circular block resampling estimates time-dependent uncertainty, and a max-t procedure adjusts the comparison across 51 candidate rules.</p>",
    "<figure><img src=\"fixed/figures/05-randomness.png\" alt=\"TCHR active return distributions under four Bootstrap processes\"><figcaption>Observed TCHR active return shown against four calibrated null distributions.</figcaption></figure>",
    "<figure><img src=\"fixed/figures/04-effects.png\" alt=\"Circular block intervals for TCHR return and incremental effects\"><figcaption>Block-bootstrap intervals for TCHR, exposure-adjusted return, confirmation, and hammer-line effects.</figcaption></figure>",
    "</section>",
    "<section id=\"results\">",
    "<h2>Fixed-sample results</h2>",
    "<table>",
    "<thead><tr><th>Measure</th><th>TCHR</th><th>Hang Seng buy-and-hold</th></tr></thead>",
    "<tbody>",
    sprintf("<tr><td>Net compound return</td><td>%s</td><td>%s</td></tr>", esc(pct(q$net, sign = TRUE)), esc(pct(b$net, sign = TRUE))),
    sprintf("<tr><td>Maximum drawdown</td><td>%s</td><td>%s</td></tr>", esc(pct(q$drawdown)), esc(pct(b$drawdown))),
    sprintf("<tr><td>Primary cost</td><td>%s bp per side</td><td>0</td></tr>", esc(trial_fee)),
    sprintf("<tr><td>Candidate-family max-t adjusted p</td><td>%s</td><td>\u2014</td></tr>", esc(formatted(mt$primary_adjusted_p, 3L))),
    "</tbody>",
    "</table>",
    "<figure><img src=\"fixed/figures/02-value-drawdown.png\" alt=\"TCHR wealth and drawdown compared with the Hang Seng Index\"><figcaption>Compounded wealth and drawdown over the fixed historical sample.</figcaption></figure>",
    "<figure><img src=\"fixed/figures/03-costs.png\" alt=\"TCHR transaction-cost sensitivity\"><figcaption>TCHR net compounding across one-way cost assumptions.</figcaption></figure>",
    "</section>",
    "<section id=\"reproduce\">",
    "<h2>Reproduce the analysis</h2>",
    "<p>Run the fixed R entry point from the repository root. It rebuilds the numerical outputs, figures, report, and validation checks.</p>",
    "<pre><code>Rscript --vanilla strategy/run-fixed.R\nRscript --vanilla strategy/run-fixed.R verify</code></pre>",
    "<div class=\"links\">",
    "<a href=\"../README.md\">Project README</a>",
    "<a href=\"fixed/protocol.md\">Fixed protocol</a>",
    "<a href=\"fixed/results/performance.csv\">Performance CSV</a>",
    "<a href=\"fixed/results/model_tail_tests.csv\">Bootstrap results</a>",
    "<a href=\"fixed/results/tchr_trades.csv\">TCHR trades</a>",
    "</div>",
    "</section>",
    "</main>",
    "<footer><div class=\"wrap\">Trend-Confirmed Hammer Reversal \u00b7 Hang Seng Index \u00b7 R statistical study</div></footer>",
    "</body>",
    "</html>"
  )
  writeLines(enc2utf8(html), "strategy/report.html", useBytes = TRUE)
}
