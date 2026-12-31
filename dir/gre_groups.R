## ============================================================================
##  RAISINS Growth Rate Estimation and Trend Analysis - grouped (panel) data
##  When a group column is chosen, every analysis is run separately for each
##  group. A total row already in the file (such as "All States") is analysed as
##  it stands and is never added to its own parts. Without a total row, additive
##  series are also summed into one combined series.
## ============================================================================

## Years as numbers. Reporting years such as 2001-02 become their first year.
## Left unchanged unless every entry can be read, so the data checks can list the bad ones.
gre_as_years <- function(x) {
  if (is.numeric(x)) return(x)
  text <- trimws(as.character(x))
  filled <- !is.na(text) & nzchar(text)
  years <- as.numeric(gre_import_year(text))
  if (any(filled) && all(is.finite(years[filled]))) years else x
}

## Yield-like columns can be rebuilt for the combined series as production / area.
gre_is_yield <- function(name) grepl("yield|productivity", name, ignore.case = TRUE)

## Numeric columns that can be summed over groups: the chosen series, area and production.
gre_additive_columns <- function(df, year_col, group_col, series) {
  cols <- setdiff(union(series, grep("area|prod", names(df), value = TRUE, ignore.case = TRUE)),
                  c(year_col, group_col))
  cols <- intersect(cols, names(df))
  cols[vapply(df[cols], is.numeric, logical(1)) & !gre_is_ratio(cols)]
}

## Name of the group that is the total of the others, or "". Recognised by its
## numbers (equal to the sum of the other groups in every shared year) or by its
## name (All ..., ... total), provided it is never smaller than any other group.
gre_total_group <- function(df, year_col, group_col, series = character()) {
  group <- trimws(as.character(df[[group_col]]))
  groups <- unique(group)
  cols <- gre_additive_columns(df, year_col, group_col, series)
  if (length(groups) < 2L || !length(cols)) return("")
  year <- as.character(df[[year_col]])
  wide <- lapply(cols, function(col) {
    m <- tapply(df[[col]], list(factor(year), factor(group, levels = groups)), function(x) x[1])
    m[stats::complete.cases(m), , drop = FALSE]
  })
  wide <- Filter(function(m) nrow(m) >= 3L, wide)
  if (!length(wide)) return("")
  every <- function(test) all(vapply(wide, test, logical(1)))
  named <- grepl("^all($|[ _-])|(^|[^a-z])total([^a-z]|$)|^(overall|combined|aggregate)$", tolower(groups))
  for (g in groups[order(!named)]) {
    is_sum <- length(groups) > 2L && every(function(m) {
      others <- rowSums(m[, colnames(m) != g, drop = FALSE])
      all(others > 0) && all(abs(m[, g] - others) <= 0.005 * others)
    })
    is_named <- named[match(g, groups)] &&
      every(function(m) all(m[, g] >= apply(m[, colnames(m) != g, drop = FALSE], 1, max)))
    if (is_sum || is_named) return(g)
  }
  ""
}

## One data frame per group in file order, with the total or combined series last.
## Returns frames, combined (the name of that last frame, or "") and from_file.
gre_group_frames <- function(df, year_col, group_col, series) {
  group <- trimws(as.character(df[[group_col]]))
  total <- gre_total_group(df, year_col, group_col, series)
  names_in_file <- unique(group)
  order_groups <- c(setdiff(names_in_file, total), if (nzchar(total)) total)
  df <- df[order(df[[year_col]]), , drop = FALSE]
  frames <- split(df, factor(trimws(as.character(df[[group_col]])), levels = order_groups))
  if (nzchar(total)) return(list(frames = frames, combined = total, from_file = TRUE))
  if (length(frames) < 2L) return(list(frames = frames, combined = "", from_file = FALSE))

  additive <- gre_additive_columns(df, year_col, group_col, series)
  years <- sort(unique(df[[year_col]]))
  combined <- setNames(data.frame(years), year_col)
  # A year counts only when every group has a value in it.
  for (col in additive) combined[[col]] <- vapply(years, function(y) {
    x <- df[[col]][df[[year_col]] == y]
    if (length(x) == length(frames) && all(is.finite(x))) sum(x) else NA_real_
  }, numeric(1))
  # Combined yield = total production / total area, in the units the file uses.
  area <- gre_measure_column(df, year_col, "area")
  production <- gre_measure_column(df, year_col, "prod")
  if (!is.na(area) && !is.na(production)) for (col in series[gre_is_yield(series)]) {
    scale <- df[[col]] * df[[area]] / df[[production]]
    scale <- scale[is.finite(scale) & scale > 0]
    if (length(scale) && all(abs(scale / stats::median(scale) - 1) < 0.02)) {
      value <- stats::median(scale) * combined[[production]] / combined[[area]]
      combined[[col]] <- ifelse(is.finite(value), value, NA_real_)
    }
  }
  usable <- vapply(combined[intersect(series, names(combined))], function(x) sum(is.finite(x)) >= 3L, logical(1))
  if (!any(usable)) return(list(frames = frames, combined = "", from_file = FALSE))
  label <- utils::tail(make.unique(c(names(frames), "All groups combined")), 1L)
  frames[[label]] <- combined
  list(frames = frames, combined = label, from_file = FALSE)
}

## Every selected analysis for one annual series set (the whole file, or one group).
gre_analyse_frame <- function(df, year_col, series, mods, alpha) {
  year <- as.numeric(df[[year_col]])
  series <- intersect(series, names(df))
  growth <- trend <- mk <- instab <- decomp <- decomp_msg <- NULL
  trend_fits <- residuals <- list()
  for (s in series) {
    y <- suppressWarnings(as.numeric(df[[s]]))
    if ("growth" %in% mods && any(is.finite(y))) {
      cg <- gre_cgr(year, y, alpha)
      growth <- rbind(growth, gre_growth_row(s, year, y, cg))
      if (!is.null(cg$residuals)) residuals[[s]] <- cg$residuals
    }
    if ("trend" %in% mods) {
      tf <- gre_trend_fit(year, y)
      if (!is.null(tf)) {
        if (!is.null(tf$fitted)) trend_fits[[s]] <- tf
        trend <- rbind(trend, cbind(Series = s, tf$table,
                                    Best = ifelse(tf$table$Model %in% tf$best, "Yes", "")))
      }
    }
    if ("mk" %in% mods) {
      m <- gre_mann_kendall(y[is.finite(y)])
      ss <- gre_sens_slope(year, y, alpha)
      if (!is.null(m))
        mk <- rbind(mk, data.frame(
          Series = s,
          `Kendall tau` = m$tau,
          `S` = m$S,
          `Z` = m$Z,
          `p-value` = m$p,
          `Trend` = ifelse(m$p < alpha,
                           ifelse(m$S > 0, "Increasing", "Decreasing"),
                           "No significant trend"),
          `Sen slope/yr` = if (!is.null(ss)) ss$slope else NA_real_,
          `Sen CI low`  = if (!is.null(ss)) ss$lower else NA_real_,
          `Sen CI high` = if (!is.null(ss)) ss$upper else NA_real_,
          check.names = FALSE))
    }
    if ("instab" %in% mods) {
      ii <- gre_instability(year, y)
      instab <- rbind(instab, data.frame(Series = s, `CV (%)` = ii$cv, `CDVI (%)` = ii$cdvi,
                                         check.names = FALSE))
    }
  }
  if ("decomp" %in% mods) {
    decomposition <- gre_decomposition(df, year_col)
    decomp <- decomposition$table
    decomp_msg <- decomposition$message
  }
  list(raw = df, year_col = year_col, series = series, alpha = alpha, growth = growth, trend = trend,
       trend_fits = trend_fits, mk = mk, instab = instab, residuals = residuals,
       decomp = decomp, decomp_msg = decomp_msg)
}

## The same table from every group, one under another, with a Group column first.
gre_stack_groups <- function(results, key) {
  rows <- lapply(names(results), function(name) {
    d <- results[[name]][[key]]
    if (!is.null(d)) cbind(Group = name, d)
  })
  do.call(rbind, rows)
}

## One row per group, so the groups can be read against each other.
gre_stack_decomposition <- function(results) {
  rows <- lapply(names(results), function(name) {
    d <- results[[name]]$decomp
    if (is.null(d)) return(NULL)
    data.frame(Group = name, `Area effect` = d$Contribution[1], `Yield effect` = d$Contribution[2],
               `Interaction effect` = d$Contribution[3], `Total change` = d$Contribution[4],
               `Area share (%)` = d$`Share (%)`[1], `Yield share (%)` = d$`Share (%)`[2],
               `Interaction share (%)` = d$`Share (%)`[3], check.names = FALSE)
  })
  do.call(rbind, rows)
}

## "Production (State A)": one name for a series within a group.
gre_series_label <- function(series, group) paste0(series, " (", group, ")")

## Runs every group and collects the tables. $groups keeps each group's own result
## (used by the plots); the other elements hold all the groups together.
gre_analyse_groups <- function(df, year_col, group_col, series, mods, alpha) {
  split_data <- gre_group_frames(df, year_col, group_col, series)
  results <- lapply(split_data$frames, gre_analyse_frame, year_col = year_col, series = series,
                    mods = mods, alpha = alpha)
  tables <- sapply(c("growth", "trend", "mk", "instab"), function(key) gre_stack_groups(results, key),
                   simplify = FALSE)
  messages <- unlist(lapply(names(results), function(name)
    if (!is.null(results[[name]]$decomp_msg)) paste0(name, ": ", results[[name]]$decomp_msg)))
  bare <- unique(unlist(lapply(results, `[[`, "decomp_msg")))
  if (length(bare) == 1L && length(messages) == length(results)) messages <- bare
  fits <- list()
  for (name in names(results)) for (s in names(results[[name]]$trend_fits))
    fits[[gre_series_label(s, name)]] <- results[[name]]$trend_fits[[s]]
  panel <- gre_panel_growth(split_data$frames, split_data$combined, year_col, series, mods, alpha)
  c(list(raw = df[order(match(trimws(as.character(df[[group_col]])), names(results)), df[[year_col]]), , drop = FALSE],
         year_col = year_col, group_col = group_col, series = series, alpha = alpha),
    tables,
    list(trend_fits = fits, decomp = gre_stack_decomposition(results),
         decomp_msg = if (length(messages)) paste(messages, collapse = " "),
         groups = results, combined = split_data$combined, combined_from_file = split_data$from_file,
         group_comparison = panel$table, group_data = panel$data,
         group_summary = gre_group_summary(tables, split_data$combined, series)))
}

## Data and growth estimates for the figures that compare groups. Yield is derived
## from area and production when the user did not choose a yield series.
gre_panel_growth <- function(frames, combined, year_col, series, mods, alpha) {
  area <- gre_measure_column(frames[[1]], year_col, "area")
  production <- gre_measure_column(frames[[1]], year_col, "prod")
  if (!is.na(area) && !is.na(production) && !any(gre_is_yield(series))) {
    yield_name <- make.unique(c(series, "Derived yield (production / area)"))[length(series) + 1L]
    frames <- lapply(frames, function(frame) {
      a <- frame[[area]]
      p <- frame[[production]]
      frame[[yield_name]] <- ifelse(is.finite(a) & a > 0 & is.finite(p) & p >= 0, p / a, NA_real_)
      frame
    })
    series <- c(series, yield_name)
  }
  tables <- paths <- list()
  # The combined series leads, so it sits apart from the groups in the figures.
  for (name in c(intersect(combined, names(frames)), setdiff(names(frames), combined))) {
    frame <- frames[[name]]
    year <- frame[[year_col]]
    scope <- if (identical(name, combined)) "Combined" else "Group"
    for (s in intersect(series, names(frame))) {
      y <- frame[[s]]
      if ("growth" %in% mods)
        tables[[length(tables) + 1L]] <- cbind(Group = name, Scope = scope,
                                               gre_growth_row(s, year, y, gre_cgr(year, y, alpha)))
      paths[[length(paths) + 1L]] <- data.frame(Group = name, Scope = scope, Year = year, Series = s, Value = y)
    }
  }
  list(table = do.call(rbind, tables), data = do.call(rbind, paths))
}

## One row per series and group with the main result of every analysis that was run.
gre_group_summary <- function(tables, combined, series) {
  keys <- unique(do.call(rbind, lapply(unname(tables), function(d) if (!is.null(d)) d[c("Series", "Group")])))
  if (is.null(keys)) return(NULL)
  keys <- keys[order(match(keys$Series, series)), , drop = FALSE]
  id <- function(d) paste(d$Series, d$Group, sep = "\r")
  take <- function(d, column) d[[column]][match(id(keys), id(d))]
  out <- keys
  if (!is.null(g <- tables$growth)) {
    out$Mean <- take(g, "Mean")
    out$`CGR (%/yr)` <- take(g, "CGR (%/yr)")
    out$`CGR p` <- take(g, "CGR p")
    # Rank 1 is the fastest growing group. The combined series is not ranked.
    ranked <- ifelse(keys$Group == combined, NA_real_, out$`CGR (%/yr)`)
    out$`CGR rank` <- stats::ave(ranked, keys$Series, FUN = function(x) rank(-x, na.last = "keep", ties.method = "min"))
    out$`CAGR (%/yr)` <- take(g, "CAGR (%/yr)")
  }
  if (!is.null(tables$mk)) {
    out$Trend <- take(tables$mk, "Trend")
    out$Trend[is.na(out$Trend)] <- "\u2014"
    out$`Sen slope/yr` <- take(tables$mk, "Sen slope/yr")
  }
  if (!is.null(tables$instab)) out$`CDVI (%)` <- take(tables$instab, "CDVI (%)")
  if (!is.null(tables$trend)) {
    best <- tables$trend[tables$trend$Best == "Yes", , drop = FALSE]
    out$`Best fit` <- take(best, "Model")
    out$`Best fit`[is.na(out$`Best fit`)] <- "\u2014"
  }
  rownames(out) <- NULL
  out
}

## Groups down the side and series across the top, for one measure.
gre_group_matrix <- function(r, measure) {
  source <- Filter(function(d) !is.null(d) && measure %in% names(d), r[c("growth", "mk", "instab")])
  if (!length(source)) return(NULL)
  d <- source[[1]]
  groups <- names(r$groups)
  out <- data.frame(Group = groups)
  for (s in intersect(r$series, d$Series)) {
    part <- d[d$Series == s, , drop = FALSE]
    out[[s]] <- part[[measure]][match(groups, part$Group)]
  }
  out
}

## Coverage table for grouped data.
gre_group_quality <- function(r, requested, checks) {
  members <- setdiff(names(r$groups), if (!r$combined_from_file) r$combined)
  years <- lapply(r$groups[members], function(g) g$raw[[g$year_col]])
  all_years <- sort(unique(unlist(years)))
  gaps <- vapply(years, function(y) length(setdiff(seq(min(all_years), max(all_years)), y)), numeric(1))
  data.frame(
    Item = c("Year column", "Period", "Input rows", "Grouping", "Groups covered", "Combined series",
             "Unrecorded years by group", requested),
    Detail = c(r$year_col, paste(min(all_years), max(all_years), sep = "\u2013"), nrow(r$raw), r$group_col,
      if (length(members) > 8L) length(members) else paste0(length(members), " \u2014 ", paste(members, collapse = ", ")),
      if (!nzchar(r$combined)) "Not available: the selected series cannot be summed over groups"
      else if (r$combined_from_file) paste0("\u201c", r$combined, "\u201d as recorded in the file; it is not added to the other groups")
      else "Sum of all groups in each year; yield is total production / total area",
      if (all(gaps == 0)) "None" else paste0(names(gaps)[gaps > 0], " (", gaps[gaps > 0], ")", collapse = ", "),
      vapply(requested, function(name) {
        if (!name %in% checks$valid) return("Excluded by data checks")
        x <- r$raw[[name]]
        paste(sum(is.finite(x)), "usable values;", sum(!is.finite(x)), "missing values;",
              sum(is.finite(x) & x <= 0), "nonpositive values")
      }, character(1))),
    row.names = NULL)
}

## The same result with only some of the groups.
gre_subset_groups <- function(r, keep) {
  keep <- intersect(names(r$groups), keep)
  rows <- function(d) if (is.null(d)) NULL else d[d$Group %in% keep, , drop = FALSE]
  for (key in c("growth", "trend", "mk", "instab", "decomp", "group_comparison", "group_data", "group_summary")) {
    d <- rows(r[[key]])
    r[key] <- list(if (!is.null(d) && nrow(d)) d)
  }
  r$groups <- r$groups[keep]
  r$raw <- r$raw[trimws(as.character(r$raw[[r$group_col]])) %in% keep, , drop = FALSE]
  # Only the calculated combined series was chosen: its rows are not in the file.
  if (!nrow(r$raw)) r$raw <- r$groups[[1]]$raw
  r$trend_fits <- r$trend_fits[names(r$trend_fits) %in%
    unlist(lapply(keep, function(name) gre_series_label(r$series, name)))]
  if (!r$combined %in% keep) r$combined <- ""
  r
}

## Names in full when there are a few, otherwise how many.
gre_name_list <- function(x, max = 8L) if (length(x) <= max) gre_join(x) else paste(length(x), "groups")

## One table per series for the report: a row for every group, fastest growth first.
gre_group_report_tables <- function(r, digits) {
  series <- unique(r$group_summary$Series)
  tables <- lapply(series, function(s) {
    d <- r$group_summary[r$group_summary$Series == s, , drop = FALSE]
    combined <- d$Group == r$combined
    d <- d[if ("CGR (%/yr)" %in% names(d)) order(combined, -d$`CGR (%/yr)`) else order(combined), , drop = FALSE]
    out <- d["Group"]
    if ("CGR (%/yr)" %in% names(d)) {
      g <- r$growth[r$growth$Series == s, , drop = FALSE]
      g <- g[match(d$Group, g$Group), , drop = FALSE]
      out$Mean <- d$Mean
      out$`CGR (%/yr)` <- d$`CGR (%/yr)`
      limits <- lapply(g[c("CGR CI low", "CGR CI high")], function(x) formatC(x, digits = digits, format = "f"))
      out$CI <- ifelse(is.finite(g$`CGR CI low`), paste(limits[[1]], "to", limits[[2]]), "\u2014")
      out$`CGR p` <- d$`CGR p`
      out$`CAGR (%/yr)` <- d$`CAGR (%/yr)`
    }
    if ("Trend" %in% names(d)) {
      out$Trend <- sub("No significant trend", "Not significant", d$Trend, fixed = TRUE)
      out$`Sen slope` <- d$`Sen slope/yr`
    }
    for (column in intersect(c("CDVI (%)", "Best fit"), names(d))) out[[column]] <- d[[column]]
    rownames(out) <- NULL
    out
  })
  setNames(tables, series)
}

## Key findings: the ends of the ranking and the overall picture, however many groups.
gre_group_findings <- function(r, digits) {
  d <- r$group_summary
  if (is.null(d)) return(character())
  unlist(lapply(unique(d$Series), function(s) {
    x <- d[d$Series == s, , drop = FALSE]
    groups <- x[x$Group != r$combined, , drop = FALSE]
    parts <- character()
    if ("CGR (%/yr)" %in% names(x)) {
      show <- function(rows) paste0(rows$Group, " (", formatC(rows$`CGR (%/yr)`, digits = min(digits, 2L), format = "f"), "%)")
      ranked <- groups[is.finite(groups$`CGR (%/yr)`), , drop = FALSE]
      ranked <- ranked[order(-ranked$`CGR (%/yr)`), , drop = FALSE]
      n <- nrow(ranked)
      parts <- c(parts,
        if (n > 6L) c(paste("fastest compound growth per year in", gre_join(show(ranked[1:3, ]))),
                      paste("slowest in", gre_join(show(ranked[n - 0:2, ]))))
        else if (n) paste("compound growth per year:", gre_join(show(ranked))),
        if (any(x$Group == r$combined & is.finite(x$`CGR (%/yr)`))) show(x[x$Group == r$combined, , drop = FALSE]))
    }
    if ("Trend" %in% names(x) && nrow(groups)) {
      count <- function(kind) sum(groups$Trend == kind)
      parts <- c(parts, paste0("Mann-Kendall trend: ", count("Increasing"), " increasing, ", count("Decreasing"),
                               " decreasing, ", count("No significant trend"), " not significant"))
    }
    if (length(parts)) paste0(s, ": ", paste(parts, collapse = "; "), ".")
  }))
}

## Interpretation of grouped data: what the groups have in common and which stand out.
gre_group_paragraphs <- function(r) {
  value <- function(x) signif(x, 3)
  # "growth was A in 5 groups, B in State C": the classes that occur, with who is in them.
  classes <- function(who, labels) {
    found <- Filter(length, who)
    paste(vapply(names(found), function(k) paste0(labels[[k]], " in ", gre_name_list(found[[k]])), ""), collapse = "; ")
  }
  extremes <- function(d, column, high, low, unit) {
    d <- d[is.finite(d[[column]]), , drop = FALSE]
    if (!nrow(d)) return(NULL)
    if (nrow(d) == 1L) return(paste0(value(d[[column]]), unit, " in ", d$Group))
    top <- d[which.max(d[[column]]), ]; bottom <- d[which.min(d[[column]]), ]
    paste0(high, " in ", top$Group, " (", value(top[[column]]), unit, ") and ", low, " in ", bottom$Group, " (", value(bottom[[column]]), unit, ")")
  }
  alpha <- r$alpha
  paras <- lapply(r$series, function(s) {
    lines <- character()
    pick <- function(d) if (is.null(d)) NULL else d[d$Series == s, , drop = FALSE]
    apart <- function(d) d[d$Group != r$combined, , drop = FALSE]
    g <- pick(r$growth)
    if (!is.null(g) && nrow(g)) {
      each <- apart(g)
      rate <- each$`CGR (%/yr)`; clear <- !is.na(each$`CGR p`) & each$`CGR p` < alpha
      range <- extremes(each, "CGR (%/yr)", "highest", "lowest", "% per year")
      if (!is.null(range)) lines <- c(lines, paste0("Compound growth (CGR) was ", range, "."),
        paste0("Growth was ", classes(list(up = each$Group[which(clear & rate > 0)], down = each$Group[which(clear & rate < 0)],
                                         flat = each$Group[which(is.finite(rate) & !clear)]),
          list(up = "positive and statistically significant", down = "negative and statistically significant",
               flat = "not statistically significant")), "."))
      blank <- each$Group[!is.finite(rate)]
      if (length(blank)) lines <- c(lines, paste0("CGR could not be estimated for ", gre_name_list(blank), "."))
      total <- g[g$Group == r$combined & is.finite(g$`CGR (%/yr)`), , drop = FALSE]
      if (nrow(total)) lines <- c(lines, paste0(r$combined, " had a CGR of ", value(total$`CGR (%/yr)`), "% per year (", gre_p_text(total$`CGR p`), ")."))
    }
    m <- pick(r$mk)
    if (!is.null(m) && nrow(m <- apart(m))) lines <- c(lines, paste0("The Mann-Kendall test found ",
      classes(split(m$Group, factor(m$Trend, c("Increasing", "Decreasing", "No significant trend"))),
        list(Increasing = "an increasing trend", Decreasing = "a decreasing trend", `No significant trend` = "no significant trend")), "."))
    ins <- pick(r$instab)
    if (!is.null(ins) && nrow(ins <- apart(ins))) {
      range <- extremes(ins, "CDVI (%)", "highest", "lowest", "%")
      if (!is.null(range)) lines <- c(lines, paste0("Instability around the trend (CDVI) was ", range, "."))
    }
    tr <- pick(r$trend)
    if (!is.null(tr)) {
      tr <- apart(tr[tr$Best == "Yes", , drop = FALSE])
      if (nrow(tr)) lines <- c(lines, paste0("The best-fitting trend was ",
        classes(split(tr$Group, factor(tr$Model, c("Linear", "Quadratic", "Cubic", "Exponential"))),
          list(Linear = "linear", Quadratic = "quadratic", Cubic = "cubic", Exponential = "exponential")), "."))
    }
    if (length(lines)) paste0(s, ". ", paste(lines, collapse = " "))
  })
  d <- r$decomp
  if (!is.null(d)) {
    each <- d[d$Group != r$combined, , drop = FALSE]
    if (nrow(each)) {
      yield_led <- abs(each$`Yield effect`) >= abs(each$`Area effect`)
      paras <- c(paras, list(paste0("Area-yield decomposition. The change in production between the first and last year was ",
        extremes(each, "Total change", "largest", "smallest (or most negative)", " units"), ". ",
        if (any(yield_led)) paste0("The yield effect was larger than the area effect in ", gre_name_list(each$Group[yield_led]), ". "),
        if (any(!yield_led)) paste0("The area effect was larger than the yield effect in ", gre_name_list(each$Group[!yield_led]), ". "),
        "These are accounting contributions and do not identify causes.")))
    }
  }
  c(unlist(paras), paste("CGR comes from a log-linear trend fitted to all years, and its p-value and the Mann-Kendall test assume independent yearly observations.",
    "The comparison is descriptive and does not test differences between groups."))
}
