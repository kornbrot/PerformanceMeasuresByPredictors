# Reaction Time Distribution Statistics Tool 2 — standard input edition (2026-12-23; A–G only)
# Standalone Shiny application. Save in its own folder as app.R.
# A=id, B=f1, C=f2 optional, D=f3 optional, E=stimulus,
# F=response optional, G=continuous measure; H onwards ignored.
# Select stimulus A; B is the other stimulus. Original estimators retained.
# 2026-12-23: blank responses affect only the response-specific blocks.

app_packages <- c("shiny","DT","readxl","openxlsx")
prepare_shiny_packages <- function(install_missing=interactive()) {
  required <- if(install_missing)c(app_packages,"rsconnect")else app_packages
  available <- function(p)tryCatch(requireNamespace(p,quietly=TRUE),error=function(e)FALSE)
  missing <- required[!vapply(required,available,logical(1))]
  if(length(missing)&&install_missing){
    install.packages(missing,repos="https://cloud.r-project.org",dependencies=NA)
    missing<-required[!vapply(required,available,logical(1))]
  }
  if(length(missing))stop("Missing packages: ",paste(missing,collapse=", "),
    ". Source this file in interactive RStudio before publishing.")
  invisible(TRUE)
}
prepare_shiny_packages()
library(shiny)
library(DT)
library(readxl)
library(openxlsx)

options(shiny.maxRequestSize = 200 * 1024^2)   # allow files up to 200 MB

# ------------------------------------------------------------------ constants
STAT_NAMES <- c("n", "mean", "sd", "skew", "p05", "p10", "p25", "p50", "p75", "p90", "p95",
                "mean_se", "sd_se", "skew_se", "p05_se", "p10_se", "p25_se", "p50_se",
                "p75_se", "p90_se", "p95_se")
PCTS <- c(5, 10, 25, 50, 75, 90, 95)
BLOCK_NAMES <- c("all", "StA", "StB", "SArA", "SArB", "SBrB", "SBrA")
FIELD_LABELS <- c(id = "Unit id", f1 = "Predictor factor 1", f2 = "Predictor factor 2", f3 = "Predictor factor 3",
                  stim = "Stimulus", resp = "Response", rt = "Continuous variable")

# ------------------------------------------------------------- core statistics
pct_sorted <- function(s, n, p) {
  # linear interpolation, same as Excel PERCENTILE.INC / R quantile type 7
  pos <- (n - 1) * p / 100
  lo <- floor(pos)
  hi <- min(lo + 1, n - 1)
  s[lo + 1] + (s[hi + 1] - s[lo + 1]) * (pos - lo)
}

adj_skew <- function(m2, m3, n) {
  # bias-adjusted sample skewness, same as Excel SKEW
  if (n < 3 || !(m2 > 1e-20)) return(NA_real_)
  m3 / m2^1.5 * sqrt(n * (n - 1)) / (n - 2)
}

# Bootstrap standard errors of skew and the 7 percentiles (returns 8 values)
boot_se <- function(x, n, B, chunk_cells = 2e6) {
  chunk <- max(1L, min(B, floor(chunk_cells / n)))
  sk <- rep(NA_real_, B)
  pc <- matrix(NA_real_, nrow = 7, ncol = B)
  pos <- (n - 1) * PCTS / 100
  lo <- floor(pos)
  hi <- pmin(lo + 1, n - 1)
  frac <- pos - lo
  done <- 0L
  while (done < B) {
    b <- min(chunk, B - done)
    cols <- (done + 1L):(done + b)
    m <- matrix(x[sample.int(n, n * b, replace = TRUE)], nrow = n, ncol = b)
    mu <- colMeans(m)
    d <- m - rep(mu, each = n)
    m2 <- colMeans(d^2)
    m3 <- colMeans(d^3)
    ok <- m2 > 1e-20
    s_chunk <- rep(NA_real_, b)
    s_chunk[ok] <- m3[ok] / m2[ok]^1.5 * sqrt(n * (n - 1)) / (n - 2)
    sk[cols] <- s_chunk
    sorted <- apply(m, 2, sort)
    pc[, cols] <- sorted[lo + 1, , drop = FALSE] +
      (sorted[hi + 1, , drop = FALSE] - sorted[lo + 1, , drop = FALSE]) * frac
    done <- done + b
  }
  se1 <- function(v) { v <- v[is.finite(v)]; if (length(v) >= 2) sd(v) else NA_real_ }
  c(se1(sk), apply(pc, 1, se1))
}

# 21 numbers for one group of trials, in the order of STAT_NAMES
describe <- function(x, B) {
  n <- length(x)
  out <- rep(NA_real_, 21)
  out[1] <- n
  if (n < 1) return(out)
  m <- mean(x)
  d <- x - m
  m2 <- mean(d^2); m3 <- mean(d^3); m4 <- mean(d^4)
  s <- if (n >= 2) sqrt(m2 * n / (n - 1)) else NA_real_
  out[2] <- m
  out[3] <- s
  out[4] <- adj_skew(m2, m3, n)
  srt <- sort(x)
  for (i in 1:7) out[4 + i] <- pct_sorted(srt, n, PCTS[i])
  if (n >= 2) out[12] <- s / sqrt(n)
  if (n >= 5) {
    if (m2 > 1e-20) {
      kap <- m4 / (m2 * m2)
      out[13] <- s * sqrt(max(kap - 1, 0) / (4 * n))
    }
    out[14:21] <- boot_se(x, n, B)
  }
  out
}

# ------------------------------------------------------------------- blocks
# Blocks in fixed order: all, StA, StB, SArA, SArB, SBrB, SBrA
# (stimulus then response; codes are positions in the stimulus / response code books)
block_specs <- function(sA, sB, rA, rB) {
  na <- NA_integer_
  list(list(s = na, r = na, name = "all"),
       list(s = sA, r = na, name = "StA"),
       list(s = sB, r = na, name = "StB"),
       list(s = sA, r = rA, name = "SArA"),
       list(s = sA, r = rB, name = "SArB"),
       list(s = sB, r = rB, name = "SBrB"),
       list(s = sB, r = rA, name = "SBrA"))
}

# Standard input shared by the Binary Decision Tools (2026-12-22).
# A=id, B=f1, C=f2 (optional), D=f3 (optional), E=stimulus,
# F=response (tool-dependent), G=continuous measure (tool-dependent).
# Columns H onwards are never used in analysis.
standard_text <- function(x) trimws(as.character(x))
standard_nonblank <- function(x) !is.na(x) & nzchar(standard_text(x))
standard_read <- function(file,min_cols) {
  ext <- tolower(tools::file_ext(file$name))
  if(!ext %in% c("csv","xlsx")) stop("Upload a CSV or XLSX file.")
  sheet <- "CSV"
  if(ext=="xlsx") {
    sheets <- readxl::excel_sheets(file$datapath)
    preferred <- match(c("userinput","input","data","sheet1"),
      tolower(gsub("[^a-zA-Z0-9]","",sheets)),nomatch=0L)
    preferred <- preferred[preferred>0L]
    sheet <- if(length(preferred))sheets[preferred[1L]]else sheets[1L]
    d <- as.data.frame(readxl::read_excel(file$datapath,sheet=sheet,
      .name_repair="minimal",col_types="text"),check.names=FALSE)
  } else {
    d <- read.csv(file$datapath,check.names=FALSE,stringsAsFactors=FALSE,
                  colClasses="character",na.strings="",row.names=NULL)
  }
  if(ncol(d)<min_cols || !nrow(d))
    stop(paste("The file requires columns A through",LETTERS[min_cols],"and at least one data row."))
  # Unused columns are identified by their data contents, not their headings.
  gp <- c(1L,2L,which(vapply(d[3:4],function(z)any(standard_nonblank(z)),logical(1)))+2L)
  hdr <- names(d)[gp]
  if(any(!nzchar(trimws(hdr))) || anyDuplicated(hdr))
    stop("Active identifier and predictor columns need nonblank, unique headings.")
  if(any(!vapply(d[1:2],function(z)any(standard_nonblank(z)),logical(1))))
    stop("Columns A and B (identifier and first predictor) are required.")
  st <- standard_text(d[[5L]])
  if(any(!standard_nonblank(st))) stop("Column E contains a missing stimulus value.")
  lev <- sort(unique(st))
  if(length(lev)!=2L)stop("Column E (stimulus) must contain exactly two distinct values.")
  list(data=d[,seq_len(min(7L,ncol(d))),drop=FALSE],sheet=sheet,
       groups=gp,stimulus=st,levels=lev,
       ignored=max(0L,ncol(d)-7L))
}

# ---------------------------------------------------------------- main run
run_stats <- function(df, m, excl, B, seed, filename, example, progress, signal_A, include_response=TRUE, worksheet="CSV") {
  B <- round(as.numeric(B)); seed <- round(as.numeric(seed))
  if (length(B) != 1 || is.na(B) || B < 200 || B > 20000)
    return(list(error = "Bootstrap resamples must be between 200 and 20,000."))
  if (length(seed) != 1 || is.na(seed)) seed <- 12345
  if (!nzchar(m$rt)) return(list(error = "Column G must contain the continuous measure."))

  blank0 <- function(v) is.na(v) | trimws(v) == ""
  if (!nzchar(m$id) || !nzchar(m$f1)) return(list(error = "Columns A and B are required."))
  for (k in c("f2", "f3"))   # a column that is completely blank is not used
    if (nzchar(m[[k]]) && all(blank0(df[[m[[k]]]]))) m[[k]] <- ""
  key_fields <- c("id", "f1", "f2", "f3")
  key_fields <- key_fields[vapply(key_fields, function(k) nzchar(m[[k]]), logical(1))]
  key_names <- unname(vapply(key_fields, function(k) m[[k]], character(1)))
  if (anyDuplicated(key_names))
    return(list(error = "Active grouping headings must be unique."))
  if (m$rt %in% key_names)
    return(list(error = "The measure heading conflicts with an active grouping heading."))

  hasS <- nzchar(m$stim)
  hasR <- nzchar(m$resp) && any(standard_nonblank(df[[m$resp]]))
  splitR <- hasR && isTRUE(include_response)
  if (!hasS) return(list(error="Column E must contain the stimulus."))
  sL <- sort(unique(standard_text(df[[m$stim]])))
  if (length(sL)!=2L || any(!standard_nonblank(sL)))
    return(list(error="Column E must contain exactly two nonblank stimulus values."))
  if (length(signal_A)!=1L || !signal_A %in% sL)
    return(list(error="Select stimulus A (signal)."))
  a_lab <- signal_A
  b_lab <- setdiff(sL,a_lab)
  n0 <- nrow(df)
  blank <- function(v) is.na(v) | trimws(v) == ""

  rt_raw <- df[[m$rt]]
  bad <- blank(rt_raw)
  for (k in key_fields) bad <- bad | blank(df[[m[[k]]]])
  s_raw <- standard_text(df[[m$stim]])
  r_raw <- if (hasR) standard_text(df[[m$resp]]) else rep(NA_character_, n0)
  if (hasS) bad <- bad | blank(s_raw)
  # A blank optional response must not change the pooled or stimulus-only sample.
  rt <- suppressWarnings(as.numeric(rt_raw))
  bad <- bad | is.na(rt) | !is.finite(rt)
  unusable <- sum(bad)
  keep <- !bad

  ex <- rep(FALSE, n0)
  if (excl) {
    ex <- keep & (rt < 0)
    if (hasR) {
      rn <- suppressWarnings(as.numeric(r_raw))
      # -1 is a no-response marker only when not a legitimate response label.
      marker <- !is.na(rn) & rn == -1 & !r_raw %in% sL
      ex <- ex | (keep & marker)
    }
    ex[is.na(ex)] <- FALSE
  }
  excluded <- sum(ex)
  use <- keep & !ex
  used <- sum(use)
  if (used == 0) return(list(error = "No usable trials were found. Check the input and exclusion settings."))

  rt <- rt[use]
  s_val <- s_raw[use]; r_val <- r_raw[use]
  missing_response <- blank(r_val)
  if (splitR && any(!missing_response & !r_val %in% c(a_lab,b_lab)))
    return(list(error=paste0("Column F response must use the same values as column E (",
      a_lab," and ",b_lab,"). Correct the response values or turn off response-specific blocks using the response checkbox.")))
  sc <- match(s_val,sL)
  rL <- sL
  rc <- if(splitR)match(r_val,rL) else rep(NA_integer_,used)

  # ---- combinations of id / f1 / f2 / f3
  nk <- length(key_fields)
  kcols <- lapply(key_fields, function(k) {
    v <- as.character(df[[m[[k]]]][use])
    if (k == "id") v <- gsub('^"+|"+$', "", v)
    v
  })
  kstr <- if (nk) do.call(paste, c(kcols, sep = "\001")) else rep("", used)
  idx_list <- split(seq_len(used), factor(kstr, levels = unique(kstr)))
  first <- vapply(idx_list, function(i) i[1], integer(1))
  ckeys <- lapply(kcols, function(v) v[first])
  if (nk) {
    ord_cols <- lapply(ckeys, function(v) {
      num <- suppressWarnings(as.numeric(v))
      if (!anyNA(num)) num else v
    })
    ord <- do.call(order, c(unname(ord_cols), list(method = "radix")))
  } else ord <- 1L
  idx_list <- idx_list[ord]
  ckeys <- lapply(ckeys, function(v) v[ord])

  sA <- match(a_lab,sL); sB <- match(b_lab,sL)
  rA <- match(a_lab,rL); rB <- match(b_lab,rL)
  specs <- block_specs(sA,sB,rA,rB)
  if (!splitR) specs <- specs[1:3]
  group_names <- vapply(specs, function(s) s$name, character(1))
  total <- length(idx_list)

  rows <- vector("list", total)
  for (ci in seq_len(total)) {
    ii <- idx_list[[ci]]
    x <- rt[ii]; scv <- sc[ii]; rcv <- rc[ii]
    vals <- vector("list", length(specs))
    for (g in seq_along(specs)) {
      sp <- specs[[g]]
      sel <- rep(TRUE, length(ii))
      if (!is.na(sp$s)) sel <- sel & scv == sp$s
      if (!is.na(sp$r)) sel <- sel & !is.na(rcv) & rcv == sp$r
      set.seed(as.integer((seed + 1000003 * ci + 8191 * g) %% 2147483647))
      vals[[g]] <- describe(x[sel], B)
    }
    rows[[ci]] <- unlist(vals)
    progress(ci, total)
  }
  mat <- do.call(rbind, rows)

  header <- c(key_names, as.vector(t(outer(group_names, STAT_NAMES, paste, sep = "_"))))
  stat_df <- as.data.frame(mat)
  tab <- if (nk) cbind(as.data.frame(ckeys, stringsAsFactors = FALSE, optional = TRUE), stat_df) else stat_df
  names(tab) <- header

  n_cols <- which(grepl("_n$", header)); n_cols <- n_cols[n_cols > nk]
  nvals <- unlist(tab[n_cols])
  id_pos <- match("id", key_fields)

  list(
    error = NULL, table = tab, header = header, nk = nk, key_names = key_names,
    groups = group_names,
    mapping = paste(vapply(names(FIELD_LABELS)[vapply(names(FIELD_LABELS), function(k) nzchar(m[[k]]), logical(1))],
                           function(k) paste0(FIELD_LABELS[[k]], " = ", m[[k]]), character(1)), collapse = "; "),
    meta = list(combos = total, ids = if (!is.na(id_pos)) length(unique(ckeys[[id_pos]])) else NA_integer_,
                used = used, excluded = excluded, unusable = unusable, excl = excl,
                B = B, seed = seed, file = filename, example = example, worksheet=worksheet, response_blocks=splitR, response_present=hasR,
                missing_response=sum(missing_response),
                kA = a_lab, kB = b_lab, none = sum(nvals == 0, na.rm = TRUE),
                small = sum(nvals > 0 & nvals < 5, na.rm = TRUE))
  )
}

# ------------------------------------------------------------------- outputs
notes_table <- function(res) {
  me <- res$meta
  data.frame(
    Item = c("What this is", "Source file", "Worksheet", "Columns used", "Row order", "Column blocks", "Response-specific blocks", "Combinations",
             "Excluded trials", "Skipped rows", "mean, mean_se", "sd, sd_se", "skew, skew_se",
             "p05 ... p95, _se", "Bootstrap", "Values"),
    Description = c(
      paste0("Distribution of a continuous measure (input units) for each combination of ",
             if (length(res$key_names)) paste(res$key_names, collapse = " x ") else "(no grouping columns)",
             "; one row per combination."),
      me$file,
      me$worksheet,
      res$mapping,
      "Sorted by the key columns in the order shown (id, then f1, f2, f3).",
      paste0(paste(res$groups, collapse = ", "),
             paste0(" (St = stimulus only; S..r.. = stimulus then response; A = ", me$kA, ", B = ", me$kB, ", chosen from column E; A = signal, B = foil. SArA = hit, SArB = miss, SBrA = false alarm, SBrB = correct rejection). "),
             "Each block: n, then the parameters (mean, sd, skew, p05 ... p95), then their standard errors (mean_se, sd_se, skew_se, p05_se ... p95_se)."),
      if(me$response_blocks)paste0("Included: hits, misses, correct rejections, false alarms. ",me$missing_response," retained observations have blank responses and contribute only to All/A/B.")else"Not included; results are All, Stimulus A and Stimulus B only.",
      paste0(me$combos, " rows", if (!is.na(me$ids)) paste0(" (", me$ids, " ids)") else "", "."),
      if (me$excl) paste0(me$excluded," trials removed before any statistic: negative measure",if(me$response_present)" or response = -1 when -1 is not a valid stimulus label"else "",".") else "No trials were removed by the optional exclusion rule.",
      paste0(me$unusable, " rows had missing or non-numeric values."),
      "Mean; SE = sd / sqrt(n). Blank if n < 2.",
      "Sample SD (n-1); blank if n < 2. SE = sd * sqrt((kappa - 1) / (4n)), kappa = sample kurtosis m4/m2^2 (non-excess). Distribution-free (delta method); equals sd/sqrt(2n) when data are normal. Needs n >= 5.",
      "Bias-adjusted sample skewness (same as Excel SKEW); blank if n < 3. SE by bootstrap, n >= 5.",
      "Percentiles with linear interpolation (same as Excel PERCENTILE.INC). SE by bootstrap, n >= 5.",
      paste0("Nonparametric: ", me$B, " resamples (with replacement) of the trials in each group; SE = standard deviation of the statistic across resamples. Random seed ", me$seed, ", so the same file gives the same numbers."),
      "Computed from the raw trials and written as values, not formulas."),
    stringsAsFactors = FALSE)
}

build_xlsx <- function(res, path) {
  h <- res$header; nk <- res$nk; tab <- res$table; nr <- nrow(tab)
  wb <- createWorkbook()
  modifyBaseFont(wb, fontSize = 10, fontName = "Arial")
  sh <- "RT stats"
  addWorksheet(wb, sh)
  writeData(wb, sh, tab, keepNA = FALSE)
  se_idx <- which(grepl("_se$", h))
  addStyle(wb, sh, createStyle(textDecoration = "bold", fgFill = "#D9E1F2", halign = "center"),
           rows = 1, cols = setdiff(seq_along(h), se_idx), gridExpand = TRUE)
  if (length(se_idx))
    addStyle(wb, sh, createStyle(textDecoration = "bold", fgFill = "#EDEDED", halign = "center"),
             rows = 1, cols = se_idx, gridExpand = TRUE)
  stat_idx <- seq_along(h)[seq_along(h) > nk]
  n_idx <- intersect(stat_idx, which(grepl("_n$", h)))
  se_val <- intersect(stat_idx, se_idx)
  oth <- setdiff(stat_idx, c(n_idx, se_val))
  rws <- 2:(nr + 1)
  if (length(n_idx)) addStyle(wb, sh, createStyle(numFmt = "0"), rows = rws, cols = n_idx, gridExpand = TRUE, stack = TRUE)
  if (length(se_val)) addStyle(wb, sh, createStyle(numFmt = "0.0000"), rows = rws, cols = se_val, gridExpand = TRUE, stack = TRUE)
  if (length(oth)) addStyle(wb, sh, createStyle(numFmt = "0.000"), rows = rws, cols = oth, gridExpand = TRUE, stack = TRUE)
  freezePane(wb, sh, firstActiveRow = 2, firstActiveCol = nk + 1)
  for (q in seq_len(nk)) {
    mx <- max(nchar(h[q]), nchar(as.character(tab[[q]])), na.rm = TRUE)
    setColWidths(wb, sh, cols = q, widths = min(30, max(8, mx + 2)))
  }
  if (length(stat_idx)) setColWidths(wb, sh, cols = stat_idx, widths = 12)

  addWorksheet(wb, "README")
  nt <- notes_table(res)
  writeData(wb, "README", nt, colNames = FALSE)
  addStyle(wb, "README", createStyle(textDecoration = "bold"), rows = seq_len(nrow(nt)), cols = 1, gridExpand = TRUE)
  setColWidths(wb, "README", cols = 1, widths = 20)
  setColWidths(wb, "README", cols = 2, widths = 140)
  saveWorkbook(wb, path, overwrite = TRUE)
}

table_text <- function(res, sep = "\t") {
  tab <- res$table
  lines <- utils::capture.output(
    utils::write.table(tab, sep = sep, quote = FALSE, row.names = FALSE, na = ""))
  paste0(paste(lines, collapse = "\n"), "\n")
}

display_table <- function(res) {
  tab <- res$table; h <- res$header; nk <- res$nk
  out <- tab
  for (j in seq_along(h)) {
    if (j <= nk) next
    v <- tab[[j]]
    s <- if (grepl("_n$", h[j])) formatC(v, format = "d", big.mark = "")
         else if (grepl("_se$", h[j])) formatC(v, format = "f", digits = 4)
         else formatC(v, format = "f", digits = 3)
    s[is.na(v)] <- ""
    out[[j]] <- s
  }
  out
}

# ------------------------------------------------------------------------ UI
ui <- fluidPage(
  tags$head(tags$style(HTML("
    body {font-size:15px;color:#17212b;}
    .well {background:#f4f6f8;border:1px solid #d8e0e6;}
    .btn-primary {background:#234c70;border-color:#234c70;}
    .msg-error {color:#a13b28;}
    .note {background:#fbf0dc;color:#8a5300;padding:8px;border-radius:6px;}
  ")),
  tags$script(HTML("
    Shiny.addCustomMessageHandler('copytext', function(text) {
      if (navigator.clipboard && navigator.clipboard.writeText) {
        navigator.clipboard.writeText(text).then(function(){
          Shiny.setInputValue('copy_status','ok',{priority:'event'});
        }, function(){Shiny.setInputValue('copy_status','fail',{priority:'event'});});
      } else Shiny.setInputValue('copy_status','fail',{priority:'event'});
    });
  "))),
  titlePanel("Reaction Time Distribution Statistics Tool 2"),
  sidebarLayout(
    sidebarPanel(width=4,
      fileInput("file","Input file (.csv or .xlsx)",accept=c(".csv",".xlsx")),
      uiOutput("stimulus_control"),
      uiOutput("response_option"),
      checkboxInput("optExcl","Exclude no-response trials (negative measure or response = -1 if not a valid category)",TRUE),
      numericInput("optB","Bootstrap resamples",5000,min=200,max=20000,step=100),
      numericInput("optSeed","Random seed",12345,step=1),
      actionButton("calc","Calculate",class="btn-primary"),
      br(),br(),
      downloadButton("dlXlsx","Download Excel"),
      downloadButton("dlCsv","Download CSV"),
      actionButton("copy","Copy results")
    ),
    mainPanel(width=8,
      textOutput("source_status"),
      uiOutput("load_msg"),
      tabsetPanel(id="main_tabs",
        tabPanel("Introduction",
          h3("Standard input file (.csv or .xlsx)"),
          p("Use your own headings in row 1. Each subsequent row is one observation."),
          tags$ul(
            tags$li("Column A: identifier (required)."),
            tags$li("Column B: predictor factor 1 (required)."),
            tags$li("Column C: predictor factor 2 (blank if unused)."),
            tags$li("Column D: predictor factor 3 (blank if unused)."),
            tags$li("Column E: stimulus (exactly two values, required)."),
            tags$li("Column F: response (optional; same values as stimulus)."),
            tags$li("Column G: continuous measure (required)."),
            tags$li("Columns H onwards: ignored.")),
          p("Upload the file, select stimulus A (signal), and click Calculate. The other stimulus is B (foil). No separate stimulus-label column is needed."),
          p("The output has one row per identifier and observed predictor combination. All, Stimulus A and Stimulus B are always reported. When response is supplied, response-specific blocks are included by default; turn them off using the response checkbox. Blank responses contribute to All, A and B but not to the response-specific blocks."),
          p("Each block includes N, mean, SD, skewness, percentiles and their standard errors. Negative measure values and response -1 (when it is not a valid category) are excluded by default; change the exclusion setting for other continuous measures if needed."),
          p("Excel contains RT stats and README; CSV contains the results.")),
        tabPanel("Input preview",DTOutput("preview")),
        tabPanel("Results",uiOutput("summary"),uiOutput("res_note"),DTOutput("tbl")),
        tabPanel("README",tableOutput("readme"))
      )
    )
  )
)

# -------------------------------------------------------------------- server
server <- function(input, output, session) {
  rv <- reactiveValues(result=NULL,msg="",kind="")
  set_msg <- function(text,kind=""){rv$msg<-text;rv$kind<-kind}
  info <- reactive({req(input$file);standard_read(input$file,7L)})
  output$stimulus_control <- renderUI({
    a<-info();v<-a$levels
    tagList(selectInput("signal_A","Stimulus A — signal value",
      c("Select signal"="",setNames(v,v)),selected=""),textOutput("foil_B"))
  })
  output$foil_B <- renderText({
    v<-info()$levels;req(input$signal_A,input$signal_A %in% v)
    paste("Stimulus B — foil value:",setdiff(v,input$signal_A))
  })
  response_present <- reactive({a<-info();any(standard_nonblank(a$data[[6L]]))})
  output$response_option <- renderUI({
    if(!response_present())return(p("Column F is blank; only All, A and B will be calculated."))
    checkboxInput("include_response","Include hit, miss, false alarm and correct rejection blocks",TRUE)
  })
  output$source_status <- renderText({
    a<-info();paste(format(nrow(a$data),big.mark=","),"input rows; worksheet:",a$sheet,
      "; ignored additional columns:",a$ignored)
  })
  output$preview <- renderDT({
    DT::datatable(head(info()$data,50L),rownames=FALSE,options=list(scrollX=TRUE,pageLength=10))
  })
  output$load_msg <- renderUI({
    if(!nzchar(rv$msg))return(NULL)
    p(class=if(rv$kind=="error")"msg-error"else "",rv$msg)
  })
  # Invalidate old results when the file or any analysis option changes.
  observeEvent(list(input$file,input$signal_A,input$include_response,input$optExcl,input$optB,input$optSeed),
               {rv$result<-NULL;set_msg("")},ignoreInit=TRUE)
  observeEvent(input$calc,{
    rv$result<-NULL
    out<-tryCatch({
      a<-info();d<-a$data
      # Map A-G by position and avoid duplicate names in unused columns.
      # Active grouping headings are preserved exactly in the output.
      gn<-names(d)[a$groups]
      nn<-make.unique(c(gn,".stimulus_internal",".response_internal",".measure_internal"))
      dd<-d[,c(a$groups,5L,6L,7L),drop=FALSE]
      names(dd)<-nn
      dd[[nn[length(nn)-2L]]]<-a$stimulus
      m<-list(id=gn[1L],f1=gn[2L],
        f2=if(3L %in% a$groups)names(d)[3L]else "",
        f3=if(4L %in% a$groups)names(d)[4L]else "",
        stim=nn[length(nn)-2L],resp=if(response_present())nn[length(nn)-1L]else "",
        rt=nn[length(nn)])
      blocks<-response_present() && !identical(input$include_response,FALSE)
      res<-withProgress(message="Calculating",value=0,
        run_stats(dd,m,isTRUE(input$optExcl),input$optB,input$optSeed,input$file$name,FALSE,
          function(done,total)setProgress(done/total,detail=sprintf("%d of %d combinations",done,total)),
          signal_A=input$signal_A,include_response=blocks,worksheet=a$sheet))
      if(is.null(res$error)){
        mapping<-c(paste0(LETTERS[a$groups]," = ",names(d)[a$groups]),
          paste0("E = ",names(d)[5L]),
          if(response_present())paste0("F = ",names(d)[6L])else "F = unused",
          paste0("G = ",names(d)[7L]),"H onwards = ignored")
        res$mapping<-paste(mapping,collapse="; ")
      }
      res
    },error=function(e)list(error=conditionMessage(e)))
    if(!is.null(out$error)){set_msg(out$error,"error")}
    else{set_msg("");rv$result<-out;updateTabsetPanel(session,"main_tabs",selected="Results")}
  })

  output$summary <- renderUI({
    req(rv$result)
    me <- rv$result$meta
    div(
      span(tags$b(me$combos), " rows"), " | ",
      if (!is.na(me$ids)) span(tags$b(me$ids), " ids | "),
      span(tags$b(format(me$used, big.mark = ",")), " trials used"), " | ",
      span(tags$b(format(me$excluded, big.mark = ",")), " excluded"), " | ",
      span(tags$b(me$unusable), " skipped (missing or non-numeric)"))
  })
  output$res_note <- renderUI({
    req(rv$result)
    me <- rv$result$meta
    if (me$small + me$none == 0) return(NULL)
    div(class = "note", sprintf("%d group(s) had fewer than 5 trials and %d had none. Their standard errors, and some statistics, are blank. Check the n columns.",
                                me$small, me$none))
  })

  output$tbl <- renderDT({
    req(rv$result)
    res <- rv$result; nk <- res$nk
    d <- display_table(res)
    opts <- list(scrollX = TRUE, scrollY = "60vh", pageLength = 50, dom = "tip", ordering = FALSE,
                 columnDefs = list(list(className = "dt-right", targets = if (nk < ncol(d)) nk:(ncol(d) - 1) else integer(0))))
    ext <- character(0)
    if (nk > 0) { ext <- "FixedColumns"; opts$fixedColumns <- list(leftColumns = nk) }
    datatable(d, rownames = FALSE, extensions = ext, options = opts, class = "compact stripe hover")
  })

  output$readme <- renderTable({req(rv$result);notes_table(rv$result)},striped=FALSE,rownames=FALSE)
  output$dlXlsx <- downloadHandler(
    filename = function() paste0("RawDistributionResults_",Sys.Date(),".xlsx"),
    content = function(file) {req(rv$result);build_xlsx(rv$result, file)})
  output$dlCsv <- downloadHandler(
    filename = function() paste0("RawDistributionResults_",Sys.Date(),".csv"),
    content = function(file) {req(rv$result);utils::write.csv(rv$result$table, file, row.names = FALSE, na = "")})

  observeEvent(input$copy, {
    req(rv$result)
    session$sendCustomMessage("copytext", table_text(rv$result, "\t"))
  })
  observeEvent(input$copy_status, {
    if (identical(input$copy_status, "ok")) showNotification("Copied. Paste into Excel or jamovi.", type = "message")
    else showNotification("Copying is blocked in this view.", type = "error")
  })
}

shinyApp(ui, server)
