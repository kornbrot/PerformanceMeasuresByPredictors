# Sensitivity Tool 1 — standard input edition (2026-12-23; A–G only)
# Standalone Shiny app: save as app.R in its own application folder.
# Source locally in interactive RStudio to install missing packages, then Run App.
# The cellwise numerical calculation is retained from Sensitivity v9.
# Standard columns A–G; extra columns ignored. File upload only.

app_packages <- c("shiny", "readxl", "writexl", "DT")
prepare_shiny_packages <- function(install_missing = interactive()) {
  required <- if (install_missing) c(app_packages, "rsconnect") else app_packages
  available <- function(p) tryCatch(requireNamespace(p, quietly=TRUE), error=function(e) FALSE)
  missing <- required[!vapply(required, available, logical(1))]
  if (length(missing) && install_missing) {
    install.packages(missing, repos="https://cloud.r-project.org", dependencies=NA)
    missing <- required[!vapply(required, available, logical(1))]
  }
  if (length(missing)) stop("Missing packages: ", paste(missing, collapse=", "),
    ". Source this file in interactive RStudio before publishing.")
  invisible(TRUE)
}
prepare_shiny_packages()
library(shiny)
options(shiny.maxRequestSize=100*1024^2)

# Kornbrot BinaryTools: cellwise signal detection statistics
# Internal calculation uses only the six relevant fields A:F.
# The signal value must be explicitly selected in the application.
# No packages required for calculations.

binary_cellwise <- function(dat, stimulus1, stimulus2, correction = TRUE) {
  if (ncol(dat) < 6L) stop('Input must include columns A:F.')
  dat <- dat[, 1:6, drop = FALSE]
  names(dat)[1:6] <- c('id','f1','f2','f3','stimulus','response')
  if (nrow(dat) > 257000L) stop('Maximum 257,000 input rows.')
  for (j in c('id','f1','f2','f3','stimulus','response')) dat[[j]] <- trimws(as.character(dat[[j]]))
  valid <- complete.cases(dat[,c('id','f1','f2','stimulus','response')]) & apply(dat[,c('id','f1','f2','stimulus','response')], 1, function(x) all(nzchar(x)))
  dat$f3[is.na(dat$f3) | !nzchar(dat$f3)] <- '(none)'
  dat <- dat[valid, , drop=FALSE]
  if (!nrow(dat)) stop('No complete observations in columns A:F.')
  stim <- unique(dat$stimulus)
  if (length(stimulus1)!=1L || length(stimulus2)!=1L ||
      is.na(stimulus1) || is.na(stimulus2) || identical(stimulus1,stimulus2))
    stop('Specify two different stimulus labels.')
  if (any(!dat$stimulus %in% c(stimulus1,stimulus2))) stop('More than two stimulus labels detected.')
  if (any(!dat$response %in% c(stimulus1,stimulus2))) stop('Response labels must match the two stimulus labels.')
  key <- unique(dat[,c('id','f1','f2','f3'),drop=FALSE]); if(nrow(key)>1280L) stop('Maximum 1,280 factorial cells.')
  out <- vector('list',nrow(key))
  for (i in seq_len(nrow(key))) {
    k <- key[i,,drop=FALSE]
    x <- dat[dat$id==k$id & dat$f1==k$f1 & dat$f2==k$f2 & dat$f3==k$f3,,drop=FALSE]
    hit <- sum(x$stimulus==stimulus1 & x$response==stimulus1)
    miss <- sum(x$stimulus==stimulus1 & x$response==stimulus2)
    fa <- sum(x$stimulus==stimulus2 & x$response==stimulus1)
    cr <- sum(x$stimulus==stimulus2 & x$response==stimulus2)
    zero <- any(c(hit,miss,fa,cr)==0)
    h <- hit; m <- miss; f <- fa; r <- cr
    if(zero && correction) {h<-h+.5; m<-m+.5; f<-f+.5; r<-r+.5}
    n1<-h+m; n2<-f+r
    if(n1==0 || n2==0) { d<-bias<-sed<-sec<-NA_real_; ph<-pf<-NA_real_ } else {
      ph<-h/n1; pf<-f/n2
      zh<-qnorm(ph); zf<-qnorm(pf)
      d<-zh-zf; bias<--(zh+zf)/2
      vh<-dnorm(zh); vf<-dnorm(zf)
      sed<-sqrt(ph*(1-ph)/n1/vh^2 + pf*(1-pf)/n2/vf^2)
      sec<-sed/2
    }
    out[[i]]<-data.frame(k, hit=hit,miss=miss,FA=fa,CR=cr,d_prime=d,c=bias,se_d_prime=sed,se_c=sec,flag=as.integer(!zero),p_hit=ph,p_FA=pf,n_stim1=hit+miss,n_stim2=fa+cr,hautus_applied=zero && correction)
  }
  do.call(rbind,out)
}

# Adapt column mappings to the original calculation without changing its formulas.
# 'columns' contains numeric positions of id, f1, optional f2/f3, stimulus, response.
# A and B are internal tokens only; the explicit input labels are recorded in README.
clean_text <- function(x) trimws(as.character(x))
nonblank <- function(x) !is.na(x) & nzchar(x)
levels_of <- function(x) sort(unique(x[nonblank(x)]))

mapped_cellwise <- function(d, columns, signal_stim, signal_resp, correction=TRUE) {
  if (nrow(d)>257000L) stop("Maximum 257,000 input rows.")
  required <- c("id","f1","stimulus","response")
  cols <- as.integer(columns)
  names(cols) <- names(columns)
  if (!all(required %in% names(cols)) || anyNA(cols[required]))
    stop("Select id, f1, stimulus and response columns.")
  used <- cols[!is.na(cols)]
  if (any(used < 1L | used > ncol(d)) || anyDuplicated(used))
    stop("Select a different column for each role.")
  stim <- clean_text(d[[cols["stimulus"]]])
  resp <- clean_text(d[[cols["response"]]])
  sl <- levels_of(stim); rl <- levels_of(resp)
  if (length(sl)!=2L) stop("The stimulus column must have exactly two nonblank values.")
  if (length(rl)!=2L) stop("The response column must have exactly two nonblank values.")
  if (length(signal_stim)!=1L || !signal_stim %in% sl)
    stop("Choose which stimulus value represents the signal (A).")
  if (length(signal_resp)!=1L || !signal_resp %in% rl)
    stop("Choose which response value means signal (A).")
  foil_stim <- setdiff(sl, signal_stim)
  foil_resp <- setdiff(rl, signal_resp)
  roles <- c("id","f1","f2","f3")
  # Unselected predictors are constant internally; they are not exported.
  g <- lapply(roles,function(role) {
    j <- cols[role]
    if (length(j)==0L || is.na(j)) rep("(none)",nrow(d)) else clean_text(d[[j]])
  })
  names(g) <- roles
  # All SELECTED group columns must be nonblank. Unused columns are never inspected.
  valid <- Reduce(`&`,c(lapply(g,nonblank),list(nonblank(stim),nonblank(resp))))
  if (!any(valid)) stop("No complete observations in the selected columns.")
  canon <- data.frame(g, stimulus=ifelse(stim==signal_stim,"A","B"),
    response=ifelse(resp==signal_resp,"A","B"),
    stringsAsFactors=FALSE,check.names=FALSE)
  canon <- canon[valid,,drop=FALSE]
  x <- binary_cellwise(canon,"A","B",correction)
  # Preserve the v9 estimates and all existing statistic names. Group names are
  # copied from the source file; only the predictors actually selected are output.
  group_keep <- which(!is.na(cols[roles]))
  group_names <- names(d)[cols[roles[group_keep]]]
  stat_names <- names(x)[-(1:4)]
  if (any(!nzchar(trimws(group_names))) || anyDuplicated(group_names) ||
      any(group_names %in% stat_names))
    stop("Selected id/predictor headings must be nonblank, unique and different from output statistic names.")
  x <- x[,c(group_keep,seq.int(5L,ncol(x))),drop=FALSE]
  names(x)[seq_along(group_keep)] <- group_names
  list(data=x, n_total=nrow(d), n_valid=sum(valid), n_excluded=sum(!valid),
       signal_stim=signal_stim, foil_stim=foil_stim,
       signal_resp=signal_resp, foil_resp=foil_resp,
       columns=cols, correction=correction,
       n_single_stimulus=sum(x$n_stim1==0 | x$n_stim2==0))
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

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body {font-size:15px;color:#17212b;}
    .well {background:#f4f6f8;border:1px solid #d8e0e6;}
    .btn-primary {background:#234c70;border-color:#234c70;}
    .help-block {font-size:13px;}
  "))),
  titlePanel("Sensitivity Tool 1 — Cellwise d′ and bias c"),
  sidebarLayout(
    sidebarPanel(width=4,
      fileInput("file","Input file (.csv or .xlsx)",accept=c(".csv",".xlsx")),
      uiOutput("stimulus_control"),
      checkboxInput("correction","Apply Hautus correction when any count is zero",TRUE),
      actionButton("calculate","Calculate",class="btn-primary"),
      br(),br(),
      downloadButton("download_xlsx","Download Excel"),
      downloadButton("download_csv","Download CSV")
    ),
    mainPanel(width=8,
      textOutput("source_status"),
      tabsetPanel(id="main_tabs",
        tabPanel("Introduction",
          h3("Standard input file (.csv or .xlsx)"),
          p("Use your own headings in row 1, with one trial per subsequent row."),
          tags$ul(
            tags$li("Column A: identifier (required)."),
            tags$li("Column B: predictor factor 1 (required)."),
            tags$li("Column C: predictor factor 2 (blank if unused)."),
            tags$li("Column D: predictor factor 3 (blank if unused)."),
            tags$li("Column E: stimulus (exactly two values, required)."),
            tags$li("Column F: response (same values as stimulus, required)."),
            tags$li("Column G: continuous measure (not used by Tool 1)."),
            tags$li("Columns H onwards: ignored.")),
          p("Upload the file, select stimulus A (signal), then Calculate. The other stimulus is B (foil). No separate stimulus-label column is needed."),
          h3("Output (.csv or .xlsx)"),
          p("One row per identifier and observed predictor combination, with raw counts, d′, bias c, standard errors, flag, proportions, stimulus totals and correction status. Excel includes Output and README."),
          p("Maximum 257,000 input rows and 1,280 factorial cells. Rows with missing selected group or response fields are excluded and counted.")),
        tabPanel("Input preview",DT::DTOutput("preview")),
        tabPanel("Results",verbatimTextOutput("status"),DT::DTOutput("results")),
        tabPanel("README",tableOutput("readme"))
      )
    )
  )
)

server <- function(input,output,session) {
  info <- reactive({req(input$file); standard_read(input$file,6L)})
  output$stimulus_control <- renderUI({
    v<-info()$levels
    tagList(selectInput("signal_stim","Stimulus A — signal value",
                          c("Select signal"="",setNames(v,v)),selected=""),
            textOutput("foil_stim"))
  })
  output$foil_stim <- renderText({
    v<-info()$levels;req(input$signal_stim,input$signal_stim %in% v)
    paste("Stimulus B — foil value:",setdiff(v,input$signal_stim))
  })
  output$source_status <- renderText({
    a<-info();paste(format(nrow(a$data),big.mark=","),"input rows; worksheet:",
      a$sheet,"; ignored additional columns:",a$ignored)
  })
  output$preview <- DT::renderDT({
    d<-head(info()$data,50L)
    DT::datatable(d,rownames=FALSE,options=list(scrollX=TRUE,pageLength=10))
  })
  settings_key <- reactive({
    list(file=input$file$datapath,signal=input$signal_stim,correction=input$correction)
  })
  calculated <- reactiveVal(NULL)
  observeEvent(input$calculate,{
    key<-settings_key()
    ans<-tryCatch({
      a<-info();d<-a$data;v<-a$levels
      if(length(input$signal_stim)!=1L || !input$signal_stim %in% v)
        stop("Select stimulus A (signal).")
      rv<-levels_of(clean_text(d[[6L]]))
      if(!setequal(rv,v)) stop("Column F response must contain the same two values as stimulus column E.")
      columns<-c(id=1L,f1=2L,f2=if(3L %in% a$groups)3L else NA_integer_,
                 f3=if(4L %in% a$groups)4L else NA_integer_,stimulus=5L,response=6L)
      r<-withProgress(message="Calculating cellwise sensitivity",value=0.5,
          mapped_cellwise(d,columns,input$signal_stim,input$signal_stim,isTRUE(input$correction)))
      r$source<-input$file$name
      r$worksheet<-a$sheet
      role_names<-vapply(r$columns,function(j)if(is.na(j))"(not used)" else paste0(LETTERS[j],": ",names(d)[j]),character(1))
      r$readme<-data.frame(
        Topic=c("Tool","Input","Worksheet",names(role_names),
          "Signal stimulus (A)","Foil stimulus (B)","Signal response (A)","Foil response (B)",
          "Input rows","Valid rows","Excluded rows","Factorial cells","Hautus correction",
          "Counts","Flag","Sensitivity","Bias","SE of d-prime","SE of c",
          "Single-stimulus cells","Unused columns"),
        Definition=c("Sensitivity Tool 1; standard input edition; 2026-12-23",r$source,r$worksheet,unname(role_names),
          r$signal_stim,r$foil_stim,r$signal_resp,r$foil_resp,
          r$n_total,r$n_valid,r$n_excluded,nrow(r$data),
          if(r$correction)"Add 0.5 to each of the four counts if any is zero."else"Off",
          "Raw counts: hit = S(A), R(A); miss = S(A), R(B); FA = S(B), R(A); CR = S(B), R(B).",
          "1 if all four raw counts are positive, 0 if any is zero.",
          "d-prime = qnorm(p_hit) - qnorm(p_FA).",
          "c = -(qnorm(p_hit) + qnorm(p_FA))/2.",
          "sqrt(p_hit*(1-p_hit)/(n1*dnorm(z_hit)^2) + p_FA*(1-p_FA)/(n2*dnorm(z_FA)^2)). Corrected totals are used when correction applies.",
          "SE(c) = SE(d-prime)/2.",
          paste(r$n_single_stimulus,"cells lack one stimulus category; as in v9, correction may yield numerical estimates, but these are not interpretable as measured sensitivity. Check n_stim1 and n_stim2."),
          "Column G and columns H onwards are not used by Tool 1."),
        stringsAsFactors=FALSE,check.names=FALSE)
      list(key=key,result=r,error=NULL)
    },error=function(e)list(key=key,result=NULL,error=conditionMessage(e)))
    calculated(ans)
    updateTabsetPanel(session,"main_tabs",selected="Results")
  })
  current <- reactive({
    a<-calculated()
    validate(need(!is.null(a),"Upload a file, select stimulus A and click Calculate."),
             need(identical(a$key,settings_key()),"Settings changed. Click Calculate again."),
             need(is.null(a$error),a$error))
    a$result
  })
  output$status <- renderText({
    r<-current()
    msg<-paste0(r$source,": ",format(r$n_valid,big.mark=",")," valid rows; ",
      format(r$n_excluded,big.mark=",")," excluded rows; ",nrow(r$data)," factorial cells.\n",
      "Flag = 0 means at least one of the four counts is zero.")
    if(r$n_single_stimulus>0L)msg<-paste0(msg,"\nWarning: ",r$n_single_stimulus,
      " cells lack one stimulus category. Do not interpret their sensitivity estimates.")
    msg
  })
  output$results <- DT::renderDT({
    r<-current()
    DT::datatable(r$data,rownames=FALSE,options=list(scrollX=TRUE,pageLength=25)) |>
      DT::formatRound(c("d_prime","c","se_d_prime","se_c","p_hit","p_FA"),digits=6)
  })
  output$readme <- renderTable({current()$readme},striped=FALSE,rownames=FALSE)
  output$download_csv <- downloadHandler(
    filename=function()paste0("SensitivityResults_",Sys.Date(),".csv"),
    content=function(file){r<-current();write.csv(r$data,file,row.names=FALSE,na="")})
  output$download_xlsx <- downloadHandler(
    filename=function()paste0("SensitivityResults_",Sys.Date(),".xlsx"),
    content=function(file){
      r<-current();writexl::write_xlsx(list(Output=r$data,README=r$readme),path=file)
    },contentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet")
}
shinyApp(ui,server)
