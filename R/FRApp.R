#' FRApp
#' @description
#' A Shiny app to fit the nonlinear mixed effects model to FRAP data. By default,
#' R opens the Shiny app in the default browser.
#'
#' @param ... Additional options passed to the Shiny
#'   application, such as \code{launch.browser},
#'   \code{port}, or \code{host}.
#'
#' @return An object of class \code{shiny.appobj}
#'   representing the Shiny application.
#'   When run interactively, the application provides
#'   an interface for fitting nonlinear mixed-effects models.
#' @importFrom shiny fluidPage
#' @importFrom shiny titlePanel
#' @importFrom shiny h4
#' @importFrom shiny fluidRow
#' @importFrom shiny column
#' @importFrom shiny fileInput
#' @importFrom shiny div
#' @importFrom shiny actionButton
#' @importFrom shiny verbatimTextOutput
#' @importFrom shiny hr
#' @importFrom shiny sidebarPanel
#' @importFrom shiny selectInput
#' @importFrom shiny checkboxGroupInput
#' @importFrom shiny numericInput
#' @importFrom shiny p
#' @importFrom shiny checkboxInput
#' @importFrom shiny downloadButton
#' @importFrom shiny textInput
#' @importFrom shiny textOutput
#' @importFrom shiny mainPanel
#' @importFrom shiny plotOutput
#' @importFrom shiny conditionalPanel
#' @importFrom shiny tableOutput
#' @importFrom shiny reactiveValues
#' @importFrom shiny observeEvent
#' @importFrom shiny req
#' @importFrom shiny updateSelectInput
#' @importFrom shiny updateCheckboxGroupInput
#' @importFrom shiny updateCheckboxInput
#' @importFrom shiny observe
#' @importFrom shiny renderPrint
#' @importFrom shiny eventReactive
#' @importFrom shiny showModal
#' @importFrom shiny showNotification
#' @importFrom shiny modalDialog
#' @importFrom shiny removeModal
#' @importFrom shiny renderPlot
#' @importFrom shiny downloadHandler
#' @importFrom shiny renderTable
#' @importFrom shiny renderText
#' @importFrom shiny updateTextInput
#' @importFrom shiny updateNumericInput
#' @importFrom shiny shinyApp
#' @importFrom grDevices dev.off
#' @importFrom grDevices pdf
#' @importFrom methods is
#' @importFrom nlme intervals
#' @importFrom nlme pdMat
#' @importFrom nlme nlme
#' @importFrom nlme nlmeControl
#' @importFrom nlme corAR1
#' @importFrom nlme corARMA
#' @importFrom nlme ranef
#' @importFrom nlme varIdent
#' @importFrom nlme varExp
#' @importFrom nlme varPower
#' @importFrom nlme varConstPower
#' @importFrom stats getInitial
#' @importFrom stats qqnorm
#' @importFrom stats formula
#' @importFrom stats predict
#' @importFrom stats residuals
#' @importFrom utils read.csv
#' @importFrom utils str
#' @importFrom utils capture.output
#' @importFrom graphics par
#' @importFrom shiny h3
#' @importFrom shiny tags
#' @importFrom shiny reactive
#' @importFrom utils tail
#'
#' @details
#' FRApp is a Shiny application providing a user-friendly
#' interface for fitting nonlinear mixed-effects regression
#' models based on an asymptotic exponential function to
#' fluorescence recovery after photobleaching (FRAP) data
#' with a hierarchical structure.
#'
#' The application accepts CSV files. By default, the field
#' separator is a semicolon and the decimal separator is
#' a period. Both can be changed through the interface.
#' The first row must contain the variable names.
#'
#' Up to three nested hierarchical levels can be specified.
#' A level may be selected without assigning random effects
#' (ID only). Such levels contribute to the construction
#' of nested grouping identifiers but are not included
#' in the random-effects structure.
#' At least one level must include random effects.
#'
#' Experimental conditions can interact with fixed effects,
#' random effects and residual variance functions.
#'
#' The application supports constant and non-constant
#' residual variance structures, as well as discrete
#' autoregressive correlation structures.
#' Autoregressive correlation is defined on observations
#' ordered by time within each innermost series, rather
#' than on the actual elapsed time between observations.
#'
#' Model results include the hierarchical structure,
#' fixed-effect estimates, random-effect standard deviations,
#' residual variance and correlation parameters, confidence
#' intervals when available, and model fit criteria.
#'
#' Estimated recovery curves are obtained from fixed-effects
#' predictions, with random effects set to zero.
#' These curves do not represent marginal predictions
#' averaged over the random-effects distribution.
#'
#' Diagnostic plots include normalized residuals versus
#' conditional fitted values and a normal Q-Q plot.
#'
#' Fitted models can be stored in a model list.
#' AIC and BIC comparisons should be restricted to models
#' fitted to the same response and observations using
#' comparable likelihoods.
#'
#' The application provides downloadable PDF model reports
#' and RData files containing fitted model objects,
#' augmented data, predictions, residuals, random effects
#' and additional model information.
#'
#' The dataAug and modelResults objects retain the original observation order, 
#' even when observations are internally reordered during model fitting 
#' to account for temporal dependence. The resid object also follows the 
#' original observation order. The pred and raneff objects retain the 
#' native output structure returned by nlme.
#'
#' The vignette describes how to reproduce the analysis
#' presented in Di Credico, G., Pelucchi, S., Pauli, F.
#' et al. Scientific Reports 15, 5790 (2025).
#' \doi{10.1038/s41598-025-87154-w}
#'
#'
#'
#' @examples
#' # Run the app
#' if (interactive()) {
#'   FRApp()
#' }
#'
#' @export
FRApp <- function(...) {
  # Shared, model-based presentation for the interface and PDF.
  readableResults <- function(model) {
    h <- attr(model, "FRApp.hierarchy")
    sp <- attr(model, "FRApp.specification")
    re <- nlme::VarCorr(model)
    rn <- rownames(re)
    sd <- suppressWarnings(as.numeric(re[, "StdDev"]))
    active <- which(h$Random.effects != "None (ID only)")
    # VarCorr lists grouping levels from outermost to innermost.
    group <- if (length(active)) h$Variable[active[1L]] else ""
    k <- 0L
    groupKeys <- character()
    rows <- list()
    for (i in seq_along(rn)) {
      if (grepl("=", rn[i], fixed = TRUE)) {
        k <- k + 1L
        groupKeys[k] <- trimws(sub("=.*", "", rn[i]))
        if (k <= length(active)) group <- h$Variable[active[k]]
      } else if (is.finite(sd[i]) && rn[i] != "Residual") {
        rows[[length(rows) + 1L]] <- data.frame(Level = group,
                                                Parameter = rn[i], SD = sd[i], check.names = FALSE)
      }
    }
    random <- if (length(rows)) do.call(rbind, rows) else
      data.frame(Level = character(), Parameter = character(), SD = numeric())
    tt <- summary(model)$tTable
    fixed <- data.frame(Parameter = rownames(tt), Estimate = tt[, "Value"],
                        SE = tt[, "Std.Error"], `p-value` = tt[, "p-value"], check.names = FALSE,
                        row.names = NULL)
    ci <- tryCatch(nlme::intervals(model, which = "fixed", level = .95)$fixed,
                   error = function(e) NULL)
    allCI <- tryCatch(nlme::intervals(model, which = "var-cov", level = .95),
                      error = function(e) NULL)
    addCI <- function(tab, mat, keys = tab$Parameter) {
      idx <- match(keys, rownames(mat))
      tab$`95% CI lower` <- if (is.null(mat)) rep(NA_real_, nrow(tab)) else mat[idx, "lower"]
      tab$`95% CI upper` <- if (is.null(mat)) rep(NA_real_, nrow(tab)) else mat[idx, "upper"]
      tab
    }
    fixed <- addCI(fixed, ci)
    random$`95% CI lower` <- rep(NA_real_, nrow(random))
    random$`95% CI upper` <- rep(NA_real_, nrow(random))
    if (length(active) == 1L && !length(groupKeys)) groupKeys <- names(model$modelStruct$reStruct)
    for (j in seq_along(active)) {
      ix <- which(random$Level == h$Variable[active[j]])
      if (length(groupKeys) >= j && groupKeys[j] %in% names(allCI$reStruct)) {
        m <- allCI$reStruct[[groupKeys[j]]]
        tmp <- addCI(random[ix, , drop = FALSE], m, paste0("sd(", random$Parameter[ix], ")"))
        random[ix, c("95% CI lower", "95% CI upper")] <- tmp[, c("95% CI lower", "95% CI upper")]
      }
    }
    component <- function(obj, mat, label) {
      if (is.null(obj)) return(NULL)
      v <- stats::coef(obj, unconstrained = FALSE)
      keys <- names(v)
      if (is.null(keys)) keys <- if (!is.null(mat) && nrow(mat) == length(v)) rownames(mat) else paste0(label, seq_along(v))
      addCI(data.frame(Parameter = keys, Estimate = as.numeric(v)), mat)
    }
    variance <- component(model$modelStruct$varStruct, allCI$varStruct, "Variance")
    correlation <- component(model$modelStruct$corStruct, allCI$corStruct, "Correlation")
    residual <- data.frame(Parameter = "Residual SD", Estimate = model$sigma,
                           `95% CI lower` = if (is.null(allCI$sigma)) NA_real_ else unname(allCI$sigma["lower"]),
                           `95% CI upper` = if (is.null(allCI$sigma)) NA_real_ else unname(allCI$sigma["upper"]), check.names = FALSE)
    quality <- data.frame(Observations = stats::nobs(model), AIC = stats::AIC(model),
                          BIC = stats::BIC(model), `Log-likelihood` = as.numeric(stats::logLik(model)), check.names = FALSE)
    settings <- data.frame(Component = c("Residual variance", "Variance by condition", "Autoregressive order"),
                           Specification = c(sp$variance, if (isTRUE(sp$varianceInteraction)) "Yes" else "No", sp$ARorder))
    list(hierarchy = h, random = random, fixed = fixed, quality = quality, settings = settings, residual = residual, variance = variance, correlation = correlation)
  }
  # Fixed-effects-only curves (random coefficients set to zero).
  drawRecovery <- function(model) {
    sp <- attr(model, "FRApp.specification")
    model$call$fixed <- sp$fixed
    d <- cbind(attr(model, "FRApp.originalData"), attr(model, "FRApp.nestedIDs"))
    if (length(sp$condition) == 1L && sp$condition %in% names(d) && !is.null(sp$conditionFactor))
      d[[sp$condition]] <- sp$conditionFactor
    ff <- if (inherits(sp$fixed, "formula")) list(sp$fixed) else sp$fixed
    usesCondition <- any(vapply(ff, function(f) any(sp$condition %in% all.vars(f[[3L]])), logical(1)))
    t <- seq(min(d[[sp$time]]), max(d[[sp$time]]), length.out = 200L)
    groups <- if (usesCondition) unique(as.character(d[[sp$condition]])) else "Fixed effects"
    curves <- lapply(groups, function(g) {
      nd <- d[rep(if (usesCondition) which(as.character(d[[sp$condition]]) == g)[1L] else 1L, length(t)), , drop = FALSE]
      nd[[sp$time]] <- t
      as.numeric(stats::predict(model, newdata = nd, level = 0))
    })
    cols <- grDevices::hcl.colors(length(groups), "Dark 3")
    graphics::plot(t, curves[[1L]], type = "n", ylim = range(unlist(curves), finite = TRUE),
                   xlab = sp$time, ylab = sp$response, main = "Estimated recovery curves")
    for (i in seq_along(curves)) graphics::lines(t, curves[[i]], col = cols[i], lwd = 2, lty = i)
    graphics::legend("bottomright", legend = groups, col = cols, lty = seq_along(groups), lwd = 2, bty = "n", cex = .85)
    graphics::mtext("Fixed-effects predictions (random effects set to zero)", side = 3, line = .15, cex = .7)
  }
  diagnosticData <- function(model) {
    Q <- ncol(model$groups)
    list(fitted = as.numeric(stats::fitted(model, level = Q)),
         residual = as.numeric(stats::residuals(model, level = Q, type = "normalized")))
  }
  drawResiduals <- function(model) {
    d <- diagnosticData(model)
    graphics::plot(d$fitted, d$residual, pch = 16, cex = .55,
                   col = grDevices::adjustcolor("black", alpha.f = .4),
                   xlab = "Conditional fitted values", ylab = "Normalized residuals")
    graphics::abline(h = 0, lty = 2, col = "grey50")
  }
  drawQQ <- function(model) {
    d <- diagnosticData(model)
    stats::qqnorm(d$residual, pch = 16, cex = .55,
                  main = "Normal Q-Q plot", ylab = "Normalized residuals")
    stats::qqline(d$residual, col = "grey50", lty = 2)
  }
  randomNote <- "SD measures between-group variability in a random coefficient, not its mean or an individual group's deviation."
  fixedNote <- "Asym: plateau; R0: initial value; lrc: log rate constant. With treatment contrasts, intercepts refer to the reference condition and other coefficients are differences from it (on the parameter scale)."
  ui <- fluidPage(
    shiny::tags$head(
      shiny::tags$style(shiny::HTML("
        #rndEff1 .shiny-options-group,
        #rndEff2 .shiny-options-group,
        #rndEff3 .shiny-options-group,
        #rndExpCond1 .shiny-options-group,
        #rndExpCond2 .shiny-options-group,
        #rndExpCond3 .shiny-options-group { display: flex !important; flex-direction: row;
          flex-wrap: wrap; align-items: center; gap: 4px 10px; }
        #rndEff1 .shiny-options-group > *,
        #rndEff2 .shiny-options-group > *,
        #rndEff3 .shiny-options-group > *,
        #rndExpCond1 .shiny-options-group > *,
        #rndExpCond2 .shiny-options-group > *,
        #rndExpCond3 .shiny-options-group > * { display: inline-flex !important; margin: 0 !important;
          width: auto !important; flex: 0 0 auto; }
        #frapp-fitting { position: fixed; inset: 0; z-index: 2000;
          background: rgba(0,0,0,.16); pointer-events: none; align-items: center;
          justify-content: center; display: none; }
        #frapp-fitting.active { display: flex; }
        #frapp-fitting .fit-box { background: white; color: #333;
          padding: 18px 26px; border-radius: 6px; text-align: center;
          max-width: 90%; }
        .frapp-dots span { display: inline-block; width: 4px; height: 4px;
          margin: 0 2px; border-radius: 50%; background: #000;
          animation: frapp-pulse 1.2s infinite ease-in-out; }
        .frapp-dots span:nth-child(2) { animation-delay: .2s; }
        .frapp-dots span:nth-child(3) { animation-delay: .4s; }
        @keyframes frapp-pulse { 0%, 80%, 100% { opacity: .2; }
          40% { opacity: 1; } }
      ")),
      shiny::tags$script(shiny::HTML("
        $(document).on('click', 'button', function() { if (this.id !== 'fit.click') return;
          $('#frapp-fitting').addClass('active').attr('aria-hidden', 'false');
        });
        $(document).on('shiny:idle shiny:disconnected', function() {
          $('#frapp-fitting').removeClass('active').attr('aria-hidden', 'true');
        });
      "))
    ),
    shiny::tags$div(id = "frapp-fitting", role = "status", `aria-live` = "polite",
                    `aria-hidden` = "true",
                    shiny::tags$div(class = "fit-box",
                                    shiny::tags$h4("Fitting the model"),
                                    shiny::tags$p("Please wait. Model fitting may take several minutes."),
                                    shiny::tags$div(class = "frapp-dots", `aria-hidden` = "true",
                                                    shiny::tags$span(), shiny::tags$span(), shiny::tags$span())
                    )
    ),
    titlePanel("FRApp - Data analysis using exponential mixed-effects models"),
    hr(),
    ## ui ---------------------------------
    h4("Data loading"),
    fluidRow(
      column(4,
             div(style = "margin-left: 15px",
                 div(style="display:inline-block; margin-right: 10px;", selectInput("sep", "Field separator", choices=c(";",",","tab","space"),
                                                                                    selected = c(";"), width = "100%")),
                 div(style="display:inline-block", selectInput("dec", "Decimal separator", choices=c(".",","),
                                                               selected = c("."), width = "100%")),
                 fileInput("data", NULL, accept = ".csv", placeholder = "Select a .csv file"),
                 actionButton("example.click", "Load example data"))
      ),
      column(8, textOutput("dataCheck"), verbatimTextOutput("contents"))),
    hr(),
    h4("Fit exponential mixed effects model"),
    sidebarPanel(
      selectInput("response", "Response variable", multiple = FALSE, choices = NULL),
      selectInput("explanatory", "Explanatory variable", multiple = FALSE, choices = NULL),
      hr(),
      h4("Hierarchical structure"),
      selectInput("lvl1", "Level 1", multiple = FALSE, choices = NULL),
      conditionalPanel("input.lvl1 && input.lvl1.trim() !== ''",
                       checkboxGroupInput("rndEff1", "Random Effects - Lvl 1", choices = c("Asym", "R0", "lrc"), inline = TRUE),
                       selectInput("lvl2", "Level 2 (nested in Lvl 1)", choices = NULL),
                       conditionalPanel("input.lvl2 && input.lvl2.trim() !== ''",
                                        checkboxGroupInput("rndEff2", "Random Effects - Lvl 2", choices = c("Asym", "R0", "lrc"), inline = TRUE),
                                        selectInput("lvl3", "Level 3 (nested in Lvl 2)", choices = NULL),
                                        conditionalPanel("input.lvl3 && input.lvl3.trim() !== ''",
                                                         checkboxGroupInput("rndEff3", "Random Effects - Lvl 3", choices = c("Asym", "R0", "lrc"), inline = TRUE)))),
      hr(),
      h4("Variance function"),
      selectInput("variance", "Variance", multiple = FALSE, choices = c("Power", "ConstantPower", "Exponential", "Constant"), selected = "Constant"),
      hr(),
      h4("Temporal dependence"),
      numericInput("corAR", "Autocorrelation order", 0, min = 0, step = 1),
      hr(),
      h4("Interactions"),
      selectInput("experimentalCond", "Experimental condition", multiple = FALSE, choices = NULL),
      conditionalPanel("input.experimentalCond && input.experimentalCond.trim() !== ''",
                       p("interacting with"),
                       checkboxGroupInput("fxExpCond", "Fixed effects", choices = c("Asym", "R0", "lrc"), inline = TRUE),
                       conditionalPanel("input.lvl1 && input.lvl1.trim() !== '' && input.rndEff1 && input.rndEff1.length > 0",
                                        checkboxGroupInput("rndExpCond1", "Lvl 1 - Random effects", choices = character(0), inline = TRUE)),
                       conditionalPanel("input.lvl2 && input.lvl2.trim() !== '' && input.rndEff2 && input.rndEff2.length > 0",
                                        checkboxGroupInput("rndExpCond2", "Lvl 2 - Random effects", choices = character(0), inline = TRUE)),
                       conditionalPanel("input.lvl3 && input.lvl3.trim() !== '' && input.rndEff3 && input.rndEff3.length > 0",
                                        checkboxGroupInput("rndExpCond3", "Lvl 3 - Random effects", choices = character(0), inline = TRUE)),
                       checkboxInput("varInt", "Variance")),
      hr(),
      actionButton("fit.click", "Fit the model"),
      div(style = "margin-top: 5px"),
      hr(),
      h4("Model list"),
      textInput("modelname", NULL, placeholder = "Model name"),
      #fluidRow(
      div(style="display:inline-block; margin-right: 10px;", actionButton("savefit.click", "Add to model list")),
      div(style="display:inline-block", actionButton("resetfit.click", "Reset model list")),
      #),
      div(style = "margin-top: 5px"),
      hr(),
      h4("Download"),
      selectInput("modeldownload", "Select a model", choices = NULL, multiple = FALSE),
      #fluidRow(
      div(style="display:inline-block; margin-right: 10px;", downloadButton("outputButtonReport", "Report")),
      div(style="display:inline-block", downloadButton("outputButtonRData", "RData")),
      #),
      hr(),
    ),
    mainPanel(
      conditionalPanel(condition = "output.resultsReady == 'yes'",
                       h3("Model results"),
                       textOutput("fitWarnings"),
                       h4("1. Hierarchy and random effects"),
                       tableOutput("hierarchySummary"),
                       shiny::uiOutput("randomResults"),
                       h4("2. Fixed effects"), tags$p(fixedNote), tableOutput("fixedResults"),
                       h4("Estimated recovery curves"),
                       plotOutput("recoveryPlot", height = "340px"),
                       h4("3. Residual structure"),
                       shiny::tags$h5(shiny::tags$strong("Variance function")),
                       tableOutput("varianceSettings"), tableOutput("varianceResults"),
                       shiny::tags$h5(shiny::tags$strong("Autocorrelation structure")),
                       tableOutput("correlationSettings"), tableOutput("correlationResults"),
                       shiny::tags$h5(shiny::tags$strong("Residual standard deviation")),
                       tableOutput("residualResults"),
                       h4("4. Model fit"), tableOutput("qualityResults"),
                       shiny::tags$details(shiny::tags$summary(class = "btn btn-default", style = "font-weight:bold; margin:12px 0;", "Show / hide full technical summary"), verbatimTextOutput("fitSummary")),
                       h4("5. Diagnostic plots")
      ),
      fluidRow(column(width = 6, plotOutput("fitPlotRes", height="auto")),
               column(width = 6, plotOutput("fitPlotQQ", height="auto"))),
      hr(),
      conditionalPanel(
        condition = "true",
        tableOutput("fitListTable")
      )
    )
  )
  
  
  server <- function(input, output, session) {
    rv <- reactiveValues()
    fit <- shiny::reactiveVal(NULL)
    
    observeEvent(list(input$data, input$sep, input$dec), {
      file <- input$data
      req(file)
      fit(NULL)
      rv$fitSumm <- NULL
      if(input$sep==";")  sep <- ";"
      if(input$sep==",")  sep <- ","
      if(input$sep=="tab")  sep <- "\t"
      if(input$sep=="space")  sep <- " "
      
      if(input$dec==".")  dec <- "."
      if(input$dec==",")  dec <- ","
      
      loaddata <- tryCatch(read.csv(file$datapath, header = TRUE, stringsAsFactors = TRUE,
                                    sep = sep, dec = dec, check.names = FALSE, fill = FALSE, row.names = NULL),
                           error = function(e) e)
      
      issue <- if (inherits(loaddata, "error")) conditionMessage(loaddata) else
        if (nrow(loaddata) == 0L || ncol(loaddata) < 3L) "Expected observations and at least three columns." else
          if (anyDuplicated(names(loaddata)) || any(!nzchar(trimws(names(loaddata))))) "Column names must be unique and non-empty." else
            NULL
      if (!is.null(issue)) {
        rv$mydata <- NULL
        showModal(modalDialog(paste("Data import failed:", issue), easyClose = TRUE, footer = NULL))
      } else {
        names(loaddata) <- make.names(names(loaddata), unique = TRUE)
        rv$mydata <- loaddata
      }
      
      updateSelectInput(session, "response", choices = c(Choose=" ", colnames(rv$mydata)), selected = " ")
      updateSelectInput(session, "explanatory", choices = c(Choose=" ", colnames(rv$mydata)), selected = " ")
      updateSelectInput(session, "lvl1", choices = c(Choose=" ", colnames(rv$mydata)), selected = " ")
      updateSelectInput(session, "lvl2", choices = c(Choose=" ", colnames(rv$mydata)), selected = " ")
      updateSelectInput(session, "lvl3", choices = c(Choose=" ", colnames(rv$mydata)), selected = " ")
      updateSelectInput(session, "experimentalCond", choices = c(Choose=" ", colnames(rv$mydata)), selected = " ")
      
      updateCheckboxGroupInput(session, "rndEff1", choices = c("Asym", "R0", "lrc"), selected = character(0))
      updateCheckboxGroupInput(session, "rndEff2", choices = c("Asym", "R0", "lrc"), selected = character(0))
      updateCheckboxGroupInput(session, "rndEff3", choices = c("Asym", "R0", "lrc"), selected = character(0))
      
      updateSelectInput(session, "variance", choices = c("Power", "ConstantPower", "Exponential", "Constant"), selected = "Constant")
      updateNumericInput(session, "corAR", value = 0)
      
      updateCheckboxInput(session, "varInt", value = FALSE)
    })
    
    observe({
      req(rv$mydata)
      rv$response <- rv$mydata[, colnames(rv$mydata) %in% input$response]
      rv$explanatory <- rv$mydata[, colnames(rv$mydata) %in% input$explanatory]
      rv$lvl1 <- rv$mydata[, colnames(rv$mydata) %in% input$lvl1]
      rv$lvl2 <- rv$mydata[, colnames(rv$mydata) %in% input$lvl2]
      rv$lvl3 <- rv$mydata[, colnames(rv$mydata) %in% input$lvl3]
      
      rv$experimentalCond <- rv$mydata[, colnames(rv$mydata) %in% input$experimentalCond]
      
      rv$responseName <- input$response
      rv$explanatoryName <- input$explanatory
      rv$lvl1Name <- input$lvl1
      rv$lvl2Name <- input$lvl2
      rv$lvl3Name <- input$lvl3
      
      rv$rndEff1 <- input$rndEff1
      rv$rndEff2 <- input$rndEff2
      rv$rndEff3 <- input$rndEff3
      
      rv$variance <- input$variance
      rv$corAR <- input$corAR
      
      rv$experimentalCondName <- input$experimentalCond
      rv$fxExpCond <- if (isTRUE(nzchar(trimws(input$experimentalCond)))) input$fxExpCond else NULL
      rv$rndExpCond1 <- if (isTRUE(nzchar(trimws(input$experimentalCond)))) intersect(input$rndExpCond1, input$rndEff1) else NULL
      rv$rndExpCond2 <- if (isTRUE(nzchar(trimws(input$experimentalCond)))) intersect(input$rndExpCond2, input$rndEff2) else NULL
      rv$rndExpCond3 <- if (isTRUE(nzchar(trimws(input$experimentalCond)))) intersect(input$rndExpCond3, input$rndEff3) else NULL
      
      rv$varInt <- isTRUE(nzchar(trimws(input$experimentalCond))) && isTRUE(input$varInt)
      
      rv$modelname <- input$modelname
    })
    
    observeEvent(input$example.click, {
      fit(NULL)
      rv$fitSumm <- NULL
      rv$mydata <- as.data.frame(FRApp::FRAPdata)
      names(rv$mydata) <- make.names(names(rv$mydata), unique = TRUE)
      rv$responseName <- "y"
      rv$explanatoryName <- "time"
      rv$lvl1Name <- "Culture.id"
      rv$lvl2Name <- "neuron"
      rv$lvl3Name <- "spine.ID"
      rv$experimentalCondName <- "genetic.id"
      
      rv$response <- rv$mydata[, rv$responseName]
      rv$explanatory <- rv$mydata[, rv$explanatoryName]
      rv$lvl1 <- rv$mydata[, rv$lvl1Name]
      rv$lvl2 <- rv$mydata[, rv$lvl2Name]
      rv$lvl3 <- rv$mydata[, rv$lvl3Name]
      rv$experimentalCond <- rv$mydata[, rv$experimentalCondName]
      
      rv$variance <- "Exponential"
      
      updateSelectInput(session, "response", choices = c(Choose=" ", colnames(rv$mydata)), selected = rv$responseName)
      updateSelectInput(session, "explanatory", choices = c(Choose=" ", colnames(rv$mydata)), selected = rv$explanatoryName)
      updateSelectInput(session, "lvl1", choices = c(Choose=" ", colnames(rv$mydata)), selected = rv$lvl1Name)
      updateSelectInput(session, "lvl2", choices = c(Choose=" ", colnames(rv$mydata)), selected = rv$lvl2Name)
      updateSelectInput(session, "lvl3", choices = c(Choose=" ", colnames(rv$mydata)), selected = rv$lvl3Name)
      updateSelectInput(session, "experimentalCond", choices = c(Choose=" ", colnames(rv$mydata)), selected = rv$experimentalCondName)
      
      updateCheckboxGroupInput(session, "rndEff1", selected = c("Asym", "R0", "lrc"))
      updateCheckboxGroupInput(session, "rndEff2", selected = c("R0"))
      updateCheckboxGroupInput(session, "rndEff3", selected = c("Asym", "R0", "lrc"))
      
      updateSelectInput(session, "variance", selected = "Exponential")
      updateNumericInput(session, "corAR", value = 1)
      
      updateCheckboxInput(session, "varInt", value = TRUE)
      #   }
    })
    
    # Clear hidden selections and restrict random interactions to active parameters.
    observeEvent(input$experimentalCond, {
      if (!nzchar(trimws(input$experimentalCond))) {
        updateCheckboxGroupInput(session, "fxExpCond", selected = character(0))
        updateCheckboxInput(session, "varInt", value = FALSE)
      }
    })
    for (k in seq_len(3L)) local({
      i <- k
      observe({
        choices <- input[[paste0("rndEff", i)]]
        current <- shiny::isolate(input[[paste0("rndExpCond", i)]])
        selected <- if (isTRUE(nzchar(trimws(input$experimentalCond)))) intersect(current, choices) else character(0)
        updateCheckboxGroupInput(session, paste0("rndExpCond", i),
                                 choices = if (length(choices)) choices else character(0), selected = selected)
      })
    })
    # Clear random effects and interactions when a level is deselected.
    for (k in seq_len(3L)) local({
      i <- k
      observeEvent(input[[paste0("lvl", i)]], {
        level <- input[[paste0("lvl", i)]]
        if (is.null(level) || !length(level) || !nzchar(trimws(level))) {
          if (i < 3L) for (j in seq.int(i + 1L, 3L))
            updateSelectInput(session, paste0("lvl", j), selected = " ")
          updateCheckboxGroupInput(session, paste0("rndEff", i), selected = character(0))
          updateCheckboxGroupInput(session, paste0("rndExpCond", i), selected = character(0))
        }
      }, ignoreNULL = FALSE)
    })
    
    ## output model tab ---------------
    output$contents <- renderPrint({
      req(rv$mydata)
      str(rv$mydata, give.attr = FALSE)
    })
    
    output$dataCheck <- renderText({
      req(rv$mydata)
      d <- rv$mydata
      missing <- sum(vapply(d, function(x) sum(is.na(x) | !nzchar(trimws(as.character(x)))), numeric(1)))
      paste(nrow(d), "rows;", ncol(d), "columns;", missing, "missing or empty cells.")
    })
    
    checkHierarchy <- function(d, hier, time, arOrder) {
      if (!length(hier) || anyDuplicated(hier) || !all(hier %in% names(d)))
        stop("Select distinct, valid grouping variables.")
      h <- d[, hier, drop = FALSE]
      if (any(vapply(h, function(x) anyNA(x) || any(!nzchar(trimws(as.character(x)))) ||
                     (is.numeric(x) && any(!is.finite(x))), logical(1))))
        stop("Missing or empty grouping identifiers.")
      notes <- paste("Hierarchy:", paste(hier, collapse = " > "))
      for (i in seq_along(hier)) {
        n <- nrow(unique(h[, seq_len(i), drop = FALSE]))
        notes <- c(notes, paste(hier[i], ":", n, "nested groups"))
        if (i > 1L) {
          if (n == nrow(unique(h[, seq_len(i-1L), drop = FALSE])))
            notes <- c(notes, "Check: adjacent levels have a one-to-one relationship.")
        }
      }
      if (length(time) == 1L && time %in% names(d)) {
        if (anyDuplicated(d[, c(hier, time), drop = FALSE])) {
          if (arOrder > 0L) stop("AR requires unique time values within each innermost group.")
          notes <- c(notes, "Duplicate time values within innermost groups.")
        }
        if (nrow(unique(h)) == nrow(d)) stop("No repeated observations within innermost groups.")
      }
      notes
    }
    
    observeEvent(input$fit.click, {
      fit(NULL)
      rv$fitSumm <- NULL
      fitWarnings <- character()
      newFit <- tryCatch(withCallingHandlers({
        if (is.null(rv$mydata)) stop("Load a valid dataset first.")
        validColumn <- function(x) length(x) == 1L && !is.na(x) &&
          nzchar(trimws(x)) && x %in% names(rv$mydata)
        if (!validColumn(rv$responseName)) stop("Select a valid response variable.")
        if (!validColumn(rv$explanatoryName)) stop("Select a valid time variable.")
        if (identical(rv$responseName, rv$explanatoryName)) stop("Response and time must be distinct.")
        for (nm in c(rv$responseName, rv$explanatoryName)) {
          x <- rv$mydata[[nm]]
          if (!is.numeric(x) || any(!is.finite(x)))
            stop(paste(nm, "must contain only finite numeric values."))
        }
        if (length(rv$corAR) != 1L || !is.numeric(rv$corAR) ||
            !is.finite(rv$corAR) || rv$corAR < 0 || rv$corAR != floor(rv$corAR))
          stop("AR order must be a non-negative integer.")
        # Hierarchical structure
        nlme.formula <- paste(rv$responseName, "~", paste("SSasymp(", rv$explanatoryName, ", Asym, R0, lrc)", collapse = ""))
        
        # Selected levels (order Lvl1 > Lvl2 > Lvl3, not the order of the csv columns)
        lvlNames <- vapply(list(rv$lvl1Name, rv$lvl2Name, rv$lvl3Name),
                           function(x) if (length(x) == 1L && !is.na(x)) x else "", character(1))
        rndEffList <- list(rv$rndEff1, rv$rndEff2, rv$rndEff3)
        rndExpList <- list(rv$rndExpCond1, rv$rndExpCond2, rv$rndExpCond3)
        selLvl <- !is.na(lvlNames) & nzchar(trimws(lvlNames))
        if (!identical(which(selLvl), seq_len(sum(selLvl))))
          stop("Select consecutive levels starting from Level 1.")
        if (anyDuplicated(lvlNames[selLvl]))
          stop("Grouping variables must be distinct.")
        # Ignore stale selections for unused levels.
        rndEffList[!selLvl] <- rep(list(NULL), sum(!selLvl))
        rndExpList[!selLvl] <- rep(list(NULL), sum(!selLvl))
        hier <- lvlNames[selLvl]
        rndEffSel <- rndEffList[selLvl]
        rndExpSel <- rndExpList[selLvl]
        hasEff <- lengths(rndEffSel) > 0L
        if (!length(hier)) stop("Select at least one hierarchical level.")
        if (!any(hasEff)) stop("Select at least one random effect.")
        if (any(hier %in% c(rv$responseName, rv$explanatoryName)))
          stop("Grouping variables cannot be response or time variables.")
        for (i in seq_along(hier)) {
          if (!all(rndExpSel[[i]] %in% rndEffSel[[i]]))
            stop("Random-effect interactions must be included in the random effects.")
        }
        hierarchyNotes <- checkHierarchy(rv$mydata, hier, rv$explanatoryName, rv$corAR)
        if (any(grepl("Duplicate time", hierarchyNotes, fixed = TRUE)))
          warning("Duplicate time values within innermost groups; check the hierarchy.")
        dataHier <- rv$mydata[, hier, drop = FALSE]
        id <- data.frame(row.names = rownames(rv$mydata))
        codes <- lapply(dataHier, function(x) as.integer(factor(x)))
        # Descriptive names in the selected hierarchy order.
        # Keep generated columns distinct from original data columns.
        nestedNames <- vapply(seq_along(hier), function(i)
          paste(hier[seq_len(i)], collapse = "."), character(1))
        id.names <- tail(make.unique(c(names(rv$mydata), nestedNames)),
                         length(hier))
        for (i in seq_along(hier)) {
          id[[id.names[i]]] <- do.call(interaction,
                                       c(unname(codes[seq_len(i)]), list(drop = TRUE, sep = ".")))
        }
        if (any(vapply(id[hasEff], nlevels, integer(1)) < 2L))
          stop("Each random-effects level must contain at least two groups.")
        rv$nhier <- ncol(id)
        condName <- rv$experimentalCondName
        usesCondition <- length(rv$fxExpCond) > 0L ||
          any(lengths(rndExpSel) > 0L) || isTRUE(rv$varInt)
        varFit <- c(rv$responseName, rv$explanatoryName)
        if (usesCondition) {
          if (!validColumn(condName)) stop("Select a valid experimental condition.")
          if (condName %in% varFit) stop("Condition must be distinct from response and time.")
          varFit <- c(varFit, condName)
        }
        dat <- cbind(rv$mydata[, varFit, drop = FALSE], id)
        if (usesCondition) {
          condition <- dat[[condName]]
          if (anyNA(condition) || any(!nzchar(trimws(as.character(condition)))))
            stop("Missing or empty experimental-condition values.")
          if (!(is.factor(condition) || is.character(condition) || is.logical(condition)))
            stop("Experimental condition must be categorical; use non-numeric category labels.")
          dat[[condName]] <- factor(condition, ordered = FALSE)
          dat[[condName]] <- droplevels(dat[[condName]])
          if (nlevels(dat[[condName]]) < 2L) stop("Experimental condition must have at least two observed levels.")
          stats::contrasts(dat[[condName]]) <- stats::contr.treatment(levels(dat[[condName]]))
        }
        inner <- tail(id.names, 1L)
        ord <- seq_len(nrow(dat))
        corObj <- NULL
        if (rv$corAR > 0) {
          if (anyDuplicated(dat[, c(inner, rv$explanatoryName)]))
            stop("AR requires unique time values within each innermost group.")
          ord <- order(dat[[inner]], dat[[rv$explanatoryName]])
          dat <- dat[ord, , drop = FALSE]
          # Use the full random-effects path, then the series level if needed.
          corGroups <- unique(c(id.names[hasEff], inner))
          corForm <- formula(paste("~ 1 |", paste(corGroups, collapse = "/")))
          corObj <- if (rv$corAR == 1) corAR1(form = corForm) else
            corARMA(form = corForm, p = rv$corAR, q = 0)
        }
        groups <- formula(paste("~", paste(id.names[hasEff], collapse = "/")))
        rv$mydataFit <- dat
        hierarchySummary <- data.frame(Level = seq_along(hier), Variable = hier,
                                       Groups = vapply(id, nlevels, integer(1)),
                                       Random.effects = vapply(rndEffSel, function(x) if (length(x))
                                         paste(x, collapse = ", ") else "None (ID only)", character(1)))
        
        # Random-effects structure of one level
        makePd <- function(eff, expCond, condName) {
          if (length(expCond) == 0L) {
            nlme::pdMat(formula(paste0(paste(eff, collapse = "+"), "~ 1")), pdClass = "pdDiag")
          } else if (setequal(eff, expCond)) {
            nlme::pdMat(formula(paste(paste0(eff, collapse = "+"), condName, sep = "~")), pdClass = "pdDiag")
          } else {
            nlme::pdMat(
              list(
                nlme::pdMat(formula(paste0(paste0(setdiff(eff, expCond), collapse = "+"), "~ 1")), pdClass = "pdDiag"),
                nlme::pdMat(formula(paste(paste0(expCond, collapse = "+"), condName, sep = "~")), pdClass = "pdDiag")
              ),
              pdClass = "pdBlocked"
            )
          }
        }
        
        rnd <- lapply(which(hasEff), function(k) makePd(rndEffSel[[k]], rndExpSel[[k]], rv$experimentalCondName))
        
        names(rnd) <- id.names[hasEff]
        parameters <- c("Asym", "R0", "lrc")
        initial <- getInitial(formula(nlme.formula), data = dat)
        fixed.formula <- lapply(parameters, function(parameter) {
          rhs <- if (parameter %in% rv$fxExpCond) condName else "1"
          formula(paste(parameter, "~", rhs))
        })
        start <- unlist(lapply(seq_along(parameters), function(i) {
          design <- stats::model.matrix(fixed.formula[[i]][-2L], data = dat)
          c(unname(initial[parameters[i]]), rep(0, ncol(design) - 1L))
        }), use.names = FALSE)
        
        # The browser-side fitting overlay is shown immediately on click.
        
        # A single fitting path for all variance and correlation structures.
        weightsObj <- NULL
        if (rv$variance != "Constant" || rv$varInt) {
          varForm <- if (rv$varInt) formula(paste0("~ fitted(.)|", rv$experimentalCondName)) else formula(~ fitted(.))
          weightsObj <- switch(rv$variance,
                               Constant = varIdent(form = formula(paste0("~ 1|", rv$experimentalCondName))),
                               Power = varPower(form = varForm),
                               ConstantPower = varConstPower(form = varForm),
                               Exponential = varExp(form = varForm))
        }
        modelFit <- nlme(formula(nlme.formula),
                         data = dat, fixed = fixed.formula, groups = groups, random = rnd,
                         start = start, weights = weightsObj, correlation = corObj,
                         method = "ML", control = nlmeControl(pnlsMaxIter = 200, maxIter = 200,
                                                              returnObject = FALSE))
        if (!is.null(modelFit)) {
          modelFit$call$fixed <- fixed.formula
          attr(modelFit, "FRApp.specification") <- list(
            response = rv$responseName, time = rv$explanatoryName,
            condition = rv$experimentalCondName,
            conditionFactor = if (usesCondition) dat[[condName]][order(ord)] else NULL,
            fixed = fixed.formula, random = rnd,
            variance = rv$variance, varianceInteraction = rv$varInt,
            ARorder = rv$corAR)
          attr(modelFit, "FRApp.originalData") <- rv$mydata
          attr(modelFit, "FRApp.nestedIDs") <- id
          attr(modelFit, "FRApp.hierarchy") <- hierarchySummary
          attr(modelFit, "FRApp.sessionInfo") <- utils::sessionInfo()
          attr(modelFit, "FRApp.fitOrder") <- ord
        }
        modelFit
      }, warning = function(w) {
        fitWarnings <<- c(fitWarnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }), error = function(e) {
        showModal(modalDialog(title = "Model fitting failed",
                              tags$pre(paste(c(conditionMessage(e), unique(fitWarnings)), collapse = "\n")),
                              easyClose = TRUE))
        NULL
      })
      fitWarnings <- unique(fitWarnings)
      if (!is.null(newFit)) {
        convergence <- grepl("failed to converge|did not converge|convergence error|iteration limit|maximum number of iterations|maxiter|step halving|false convergence|singular convergence",
                             fitWarnings, ignore.case = TRUE)
        if (any(convergence)) {
          showModal(modalDialog(title = "Potential convergence failure",
                                tags$pre(paste(fitWarnings, collapse = "\n")), easyClose = TRUE))
          newFit <- NULL
        } else {
          attr(newFit, "FRApp.fitWarnings") <- fitWarnings
          if (length(fitWarnings)) showModal(modalDialog(title = "Model fitted with warnings",
                                                         tags$pre(paste(fitWarnings, collapse = "\n")), easyClose = TRUE))
        }
      }
      fit(newFit)
    }, ignoreInit = TRUE)
    
    output$fitWarnings <- renderText({
      req(fit())
      w <- attr(fit(), "FRApp.fitWarnings")
      if (length(w)) paste("Fitting warnings:", paste(w, collapse = "; ")) else ""
    })
    output$hierarchySummary <- renderTable({
      req(fit())
      attr(fit(), "FRApp.hierarchy")
    })
    results <- reactive({ req(fit()); readableResults(fit()) })
    output$resultsReady <- shiny::renderText({ if (is.null(fit())) "no" else "yes" })
    shiny::outputOptions(output, "resultsReady", suspendWhenHidden = FALSE)
    output$randomResults <- shiny::renderUI({
      rr <- results()
      shiny::tagList(lapply(seq_len(nrow(rr$hierarchy)), function(j) {
        level <- rr$hierarchy$Variable[j]
        d <- rr$random[rr$random$Level == level, -1, drop = FALSE]
        shiny::tags$div(style = "border-bottom:1px solid #ddd;padding:8px 0;",
                        shiny::tags$h5(paste("Level", j, "-", level)),
                        if (!nrow(d)) shiny::tags$p("No random effects at this level.") else
                          shiny::tags$table(class = "table table-condensed",
                                            shiny::tags$thead(shiny::tags$tr(lapply(names(d), shiny::tags$th))),
                                            shiny::tags$tbody(lapply(seq_len(nrow(d)), function(i) {
                                              shiny::tags$tr(lapply(d[i, , drop = FALSE], function(v) {
                                                shiny::tags$td(if (is.na(v)) "NA" else if (is.numeric(v)) format(signif(v, 4)) else v)
                                              }))
                                            })))
        )
      }))
    })
    output$residualResults <- renderTable(results()$residual, digits = 4)
    output$fixedResults <- renderTable(results()$fixed, digits = 5)
    output$qualityResults <- renderTable(results()$quality, digits = 4)
    output$varianceSettings <- renderTable(results()$settings[1:2, , drop = FALSE])
    output$correlationSettings <- renderTable(results()$settings[3, , drop = FALSE])
    output$varianceResults <- renderTable({ req(!is.null(results()$variance)); results()$variance }, digits = 4)
    output$correlationResults <- renderTable({ req(!is.null(results()$correlation)); results()$correlation }, digits = 4)
    # output fitted model
    output$fitSummary <- renderPrint({
      req(fit())
      rv$fitSumm <- summary(fit())
      summary(fit())
    })
    output$recoveryPlot <- renderPlot({ req(fit()); drawRecovery(fit()) })
    output$fitPlotRes <- renderPlot({
      req(fit())
      drawResiduals(fit())
    }, height = function() {
      session$clientData$output_fitPlotRes_width
    })
    
    output$fitPlotQQ <- renderPlot({
      req(fit())
      drawQQ(fit())
    }, height = function() {
      session$clientData$output_fitPlotRes_width
    })
    # save the fitted model
    rv$counter <- 0
    
    observeEvent(input$savefit.click, {
      req(fit())
      if (!nzchar(trimws(rv$modelname))) {
        showModal(modalDialog(paste0("Model name is missing"), easyClose = TRUE, footer = NULL))
      }else{
        if (rv$modelname %in% names(rv$fitList)) {
          showModal(modalDialog(paste0("Duplicated model name, change the name of the model"), easyClose = TRUE, footer = NULL))
        } else {
          rv$counter <- rv$counter + 1
          rv$fitList[[rv$modelname]] <- fit()
          
          output$fitListTable <- renderTable({
            req(rv$fitList)
            models <- rv$fitList
            data.frame(Name = names(models),
                       df = vapply(models, function(m) as.numeric(attr(stats::logLik(m), "df")), numeric(1)),
                       AIC = vapply(models, stats::AIC, numeric(1)),
                       BIC = vapply(models, stats::BIC, numeric(1)),
                       logLik = vapply(models, function(m) as.numeric(stats::logLik(m)), numeric(1)),
                       row.names = NULL)
          }, digits = 3)
          showNotification(paste0(rv$modelname, " added to model list"),
                           type = "message", duration = 5)
        }
        
        rv$modelname <- " "
        updateTextInput(session, "modelname", value = " ")
      }
    })
    
    # save and reset the fitted model
    observeEvent(input$resetfit.click, {
      rv$fitList <- NULL
      output$fitListTable <- renderTable({})
      showNotification("Model list is empty", type = "message", duration = 5)
      rv$counter <- 0
    })
    
    ## Download tab ---------------------
    observe({
      updateSelectInput(session, "modeldownload", choices = c(" ", names(rv$fitList)))
    })
    
    output$outputButtonReport <- downloadHandler(
      filename = function() {
        paste("FRAppReport", format(Sys.time(), "%Y%m%d-%H%M%S"), ".pdf", sep = "")
      },
      content = function(file) {
        req(input$modeldownload %in% names(rv$fitList))
        selectedModel <- which(names(rv$fitList) %in% input$modeldownload)
        fitListSel <- rv$fitList[[selectedModel]]
        
        grDevices::pdf(file, width = 8.27, height = 11.69, paper = "special",
                       family = "Helvetica", onefile = TRUE)
        on.exit(grDevices::dev.off(), add = TRUE)
        page <- 0L
        # Preserve whitespace and alignment; paginate rather than shrink whole reports.
        textPages <- function(heading, lines) {
          lines <- as.character(lines)
          if (!length(lines)) lines <- "Not available"
          lines <- gsub("\\t", "    ", lines)
          for (first in seq.int(1L, length(lines), by = 55L)) {
            chunk <- lines[first:min(first + 54L, length(lines))]
            page <<- page + 1L
            graphics::par(mar = c(0, 0, 0, 0), family = "sans")
            graphics::plot.new()
            graphics::plot.window(xlim = c(0, 1), ylim = c(0, 1), xaxs = "i", yaxs = "i")
            graphics::text(.065, .96, "FRApp | Model report", adj = c(0, 1), cex = 1.05, font = 2)
            graphics::text(.065, .92, paste0(heading, if (first > 1L) " (continued)" else ""), adj = c(0, 1), cex = 1.25, font = 2)
            graphics::segments(.065, .89, .935, .89, col = "grey65")
            widths <- graphics::strwidth(chunk, family = "mono", cex = .85)
            scale <- min(.85, .85 * .87 / max(c(widths, .001)))
            graphics::text(.065, .865 - (seq_along(chunk) - 1L) * .0145,
                           chunk, adj = c(0, 1), family = "mono", cex = scale,
                           font = if (heading == "Model specification and results") ifelse(grepl("^[1-4]\\. ", chunk) | chunk %in% c("Variance function", "Autocorrelation structure", "Residual standard deviation"), 2, 1) else 1)
            graphics::text(.935, .035, paste("Page", page), adj = c(1, 0), cex = .75)
          }
        }
        rr <- readableResults(fitListSel)
        tab <- function(x) capture.output(print(x, row.names = FALSE, digits = 5))
        textPages("Model specification and results", c(
          paste("Model:", names(rv$fitList)[selectedModel]),
          paste("Mean function:", paste(deparse(stats::formula(fitListSel)), collapse = " ")),
          "", "1. Hierarchy and random effects", tab(rr$hierarchy), "",
          strwrap(randomNote, width = 90),
          unlist(lapply(rr$hierarchy$Variable, function(g) c(g,
                                                             if (any(rr$random$Level == g)) tab(rr$random[rr$random$Level == g, -1, drop = FALSE]) else "No random effects", ""))),
          "2. Fixed effects", strwrap(fixedNote, width = 90), tab(rr$fixed), "",
          "3. Residual structure",
          "Variance function", tab(rr$settings[1:2, , drop = FALSE]),
          if (!is.null(rr$variance)) tab(rr$variance), "",
          "Autocorrelation structure", tab(rr$settings[3, , drop = FALSE]),
          if (!is.null(rr$correlation)) tab(rr$correlation), "",
          "Residual standard deviation", tab(rr$residual), "",
          "4. Model fit", tab(rr$quality)))
        page <- page + 1L
        graphics::par(mfrow = c(1, 1), mar = c(5, 5, 4, 2))
        drawRecovery(fitListSel)
        graphics::mtext(paste("Page", page), side = 1, line = 4, adj = 1, cex = .75)
        # Both diagnostics use exactly the same residuals as the interface.
        page <- page + 1L
        graphics::par(mfrow = c(2, 1), mar = c(4, 4.5, 2, 1), oma = c(2, 0, 3, 0))
        drawResiduals(fitListSel)
        drawQQ(fitListSel)
        graphics::mtext("FRApp | Diagnostic plots", side = 3, outer = TRUE, line = 1, font = 2)
        graphics::mtext(paste("Page", page), side = 1, outer = TRUE, adj = .95)
        graphics::par(mfrow = c(1, 1), oma = c(0, 0, 0, 0))
        textPages("Technical summary", capture.output(summary(fitListSel)))
        fitWarnings <- attr(fitListSel, "FRApp.fitWarnings")
        textPages("Fitting warnings", if (is.null(fitWarnings)) "Warnings not recorded." else
          if (length(fitWarnings)) fitWarnings else "No fitting warnings recorded.")
        info <- attr(fitListSel, "FRApp.sessionInfo")
        if (is.null(info)) info <- utils::sessionInfo()
        
        installedVersion <- tryCatch(
          as.character(utils::packageVersion("FRApp")),
          error = function(e) "Not installed"
        )
        
        appEnvironment <- environment(FRApp)
        
        isPackageNamespace <- isNamespace(appEnvironment) &&
          identical(getNamespaceName(appEnvironment), "FRApp")
        
        appVersion <- if (isPackageNamespace) {
          tryCatch(
            as.character(getNamespaceVersion(appEnvironment)),
            error = function(e) "Unknown"
          )
        } else {
          "Development or sourced script"
        }
        
        textPages(
          "Software information",
          c(
            paste("FRApp application version:", appVersion),
            paste("FRApp package version on disk:", installedVersion),
            "",
            capture.output(print(info))
          )
        )
      }
    )
    
    output$outputButtonRData <- downloadHandler(
      filename = function() {
        paste("FRAppRData", format(Sys.time(), "%Y%m%d-%H%M%S"), ".RData", sep = "")
      },
      content = function(file) {
        req(input$modeldownload %in% names(rv$fitList))
        selectedModel <- which(names(rv$fitList) %in% input$modeldownload)
        fitListSel <- rv$fitList[[selectedModel]]
        
        fit <- fitListSel
        original <- attr(fit, "FRApp.originalData")
        ids <- attr(fit, "FRApp.nestedIDs")
        dataAug <- cbind(original, ids)
        Q <- ncol(fit$groups)
        # nlme returns fitted values in the input fitting-data order.
        ord <- attr(fit, "FRApp.fitOrder")
        restore <- function(x) {
          stopifnot(length(x) == nrow(dataAug))
          as.numeric(x)[order(ord)]
        }
        CI <- tryCatch(intervals(fit), error = function(e) e)
        resid <- restore(residuals(fit, level = Q, type = "response"))
        pred <- predict(fit, level = 0:Q)
        raneff <- ranef(fit, level = seq_len(Q))
        modelResults <- dataAug
        modelResults$.fitted_population <- restore(stats::fitted(fit, level = 0))
        modelResults$.fitted_conditional <- restore(stats::fitted(fit, level = Q))
        modelResults$.residual_response <- resid
        modelResults$.residual_pearson <- restore(residuals(fit, level = Q, type = "pearson"))
        modelResults$.residual_normalized <- restore(residuals(fit, level = Q, type = "normalized"))
        modelInfo <- list(modelName = input$modeldownload,
                          hierarchy = attr(fit, "FRApp.hierarchy"),
                          sessionInfo = attr(fit, "FRApp.sessionInfo"), fitOrder = ord,
                          method = fit$method, AIC = stats::AIC(fit), BIC = stats::BIC(fit),
                          logLik = as.numeric(stats::logLik(fit)),
                          confidenceIntervalsAvailable = !inherits(CI, "error"))
        save(fit, dataAug, pred, CI, resid, raneff, modelResults, modelInfo, file = file)
      }
    )
    
  }
  
  # Run the application
  # Application options
  appOptions <- list(...)
  
  if (!"launch.browser" %in% names(appOptions)) {
    appOptions$launch.browser <- TRUE
  }
  
  # Run the application
  shinyApp(
    ui = ui,
    server = server,
    options = appOptions
  )
}
