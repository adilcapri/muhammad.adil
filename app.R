###############################################################################
#  MVA STUDIO - Multivariate Analysis App (R Shiny)
#  Multivariate Analysis | MS Business Analytics
#
#  HOW TO RUN: open this file in RStudio and click "Run App" (top right).
#
#  CONTENTS
#   1. Setup and libraries
#   2. Helper functions (data loading, cleaning, colours)
#   3. User interface (what you see)
#   4. Server (the calculations): Data, Explore, Correlation, Assumptions,
#      PCA, Factor Analysis, Cluster, Discriminant, MANOVA, MDS, Canonical
###############################################################################


# =============================================================================
# 1. SETUP AND LIBRARIES
# =============================================================================
pkgs <- c("shiny", "ggplot2", "ggrepel", "readxl", "psych")   # packages needed
new  <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(new) > 0 && interactive()) install.packages(new)   # own computer only, never on the server

library(shiny)      # builds the app
library(ggplot2)    # colourful graphs
library(ggrepel)    # labels that do not overlap
library(MASS)       # discriminant analysis (comes with R)
library(cluster)    # silhouette width (comes with R)
# readxl (Excel files) and psych (KMO, factor analysis) are called as pkg::fun

options(shiny.maxRequestSize = 50 * 1024^2)                   # uploads up to 50 MB


# =============================================================================
# 2. HELPER FUNCTIONS
# =============================================================================
navy <- "#14213D"; teal <- "#0F9D9A"; coral <- "#FF6B5B"
gold <- "#F4B942"; plum <- "#6C5CE7"
base_cols <- c(teal, coral, gold, plum, navy, "#2E8B57", "#D6336C", "#3A86FF")
pal <- function(n) if (n <= length(base_cols)) base_cols[seq_len(n)] else
  colorRampPalette(base_cols)(n)

theme_mva <- theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", colour = navy),
        plot.subtitle = element_text(colour = "grey35"),
        panel.grid.minor = element_blank(), legend.position = "bottom")
theme_set(theme_mva)

heat_fill <- scale_fill_gradient2(low = coral, mid = "white", high = teal,
                                  midpoint = 0, limits = c(-1, 1))

# Turn almost any R object or uploaded sheet into a tidy data frame
clean_df <- function(x) {
  if (is.null(x) || inherits(x, "dist") || is.table(x)) return(NULL)
  if (is.ts(x) || is.matrix(x)) x <- as.data.frame(x)
  if (!is.data.frame(x) || ncol(x) == 0 || nrow(x) == 0) return(NULL)
  rn <- rownames(x)
  x  <- as.data.frame(x)
  # keep only ordinary columns
  keep <- vapply(x, function(v) is.atomic(v) && is.null(dim(v)), logical(1))
  x <- x[, keep, drop = FALSE]
  if (ncol(x) == 0) return(NULL)
  for (j in seq_along(x)) {
    if (is.character(x[[j]])) {                      # text that is really numbers
      v <- trimws(x[[j]]); v[v == ""] <- NA
      x[[j]] <- type.convert(v, as.is = TRUE)
    }
  }
  names(x) <- make.unique(ifelse(is.na(names(x)) | names(x) == "", "V", names(x)))
  if (!is.null(rn) && !all(grepl("^[0-9]+$", rn))) {  # meaningful row names
    x <- cbind(Name = rn, x)
    names(x) <- make.unique(names(x))
  }
  rownames(x) <- NULL
  x
}

# Is a data set big enough for multivariate analysis?
usable <- function(d) !is.null(d) && nrow(d) >= 5 && sum(vapply(d, is.numeric, logical(1))) >= 2

# Load every usable built-in data set of one R package
package_datasets <- function(pkg) {
  items <- tryCatch(data(package = pkg)$results[, "Item"], error = function(e) character(0))
  out <- list()
  for (it in items) {
    obj  <- sub(" .*", "", it)                                   # object name
    file <- if (grepl("\\(", it)) sub(".*\\((.*)\\)", "\\1", it) else obj
    env  <- new.env()
    d <- tryCatch({
      suppressWarnings(data(list = file, package = pkg, envir = env))
      clean_df(get(obj, envir = env))
    }, error = function(e) NULL)
    if (usable(d)) out[[obj]] <- d
  }
  out
}

# Columns that can define groups (text, factor, or a number with few values)
group_candidates <- function(d) {
  names(d)[vapply(d, function(v) {
    k <- length(unique(v[!is.na(v)]))
    k >= 2 && k < length(v) && (if (is.numeric(v)) k <= 10 else k <= 30)
  }, logical(1))]
}

fmt_p <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "< 0.001", sprintf("%.3f", p)))

with_names <- function(m, first = "Variable") {          # row names -> first column
  out <- data.frame(rownames(m), as.data.frame(m), check.names = FALSE, row.names = NULL)
  names(out)[1] <- first
  out
}

# A box with plain-English interpretation
explain <- function(...) div(class = "explain", tags$b("What does this tell us?"), tags$ul(
  lapply(Filter(Negate(is.null), list(...)), tags$li)))


# =============================================================================
# 3. USER INTERFACE
# =============================================================================
plot_ui <- function(id, height = "460px") tagList(
  plotOutput(id, height = height),
  downloadButton(paste0("dl_", id), "Download graph (PNG)", class = "btn-sm"))

table_ui <- function(id, title) tagList(
  h4(title), div(class = "scroll", tableOutput(id)),
  downloadButton(paste0("dl_", id), "Download table (CSV)", class = "btn-sm"))

css <- sprintf("
  body { background:#F7F9FC; }
  .title-bar { background:%s; color:white; padding:14px 22px; margin:0 -15px 15px;
               border-bottom:5px solid %s; }
  .title-bar h2 { margin:0; font-weight:700; }
  .well { background:white; border-top:4px solid %s; }
  .nav-pills > li > a { color:%s; font-weight:600; padding:8px 12px; }
  .nav-pills > li.active > a, .nav-pills > li.active > a:hover,
  .nav-pills > li.active > a:focus { background:%s; }
  .tab-content { background:white; padding:18px; border-radius:8px; margin-top:10px; }
  .explain { background:#EAF7F6; border-left:5px solid %s; padding:12px 16px;
             margin:14px 0; border-radius:4px; }
  .scroll { overflow:auto; max-height:420px; margin-bottom:6px; }
  h4 { color:%s; font-weight:700; margin-top:22px; }
", navy, coral, teal, navy, teal, teal, navy)

ui <- fluidPage(
  tags$head(tags$style(HTML(css))),
  div(class = "title-bar", h2("MVA Studio"),
      "Multivariate Analysis for Business Analytics"),
  sidebarLayout(
    sidebarPanel(width = 3,
      h4("1. Choose data"),
      radioButtons("source", NULL, c("Built-in R data set" = "r",
                                     "Upload Excel / CSV file" = "file")),
      conditionalPanel("input.source == 'r'",
        selectizeInput("pkg", "R package", choices = "datasets"),
        selectInput("dset", "Data set", choices = NULL)),
      conditionalPanel("input.source == 'file'",
        fileInput("file", "Excel (.xlsx, .xls) or CSV", accept = c(".xlsx", ".xls", ".csv")),
        uiOutput("sheet_ui"),
        helpText("First row = column names. One row per observation."),
        downloadLink("dl_sample", "Download practice data (Excel)")),
      h4("2. Choose variables"),
      uiOutput("var_ui"),
      checkboxInput("std", "Standardise variables (recommended)", TRUE),
      helpText("Standardising is used in PCA, Cluster and MDS.")
    ),
    mainPanel(width = 9,
      tabsetPanel(type = "pills",

        tabPanel("Data", uiOutput("data_info"),
                 table_ui("tb_data", "Data preview (first 100 rows; download gives all)"),
                 table_ui("tb_types", "Column types")),

        tabPanel("Explore",
          table_ui("tb_desc", "Summary statistics"),
          h4("Box plots"),
          fluidRow(column(6, checkboxInput("box_std", "Show standardised values", TRUE)),
                   column(6, checkboxInput("box_grp", "Split by group variable", FALSE))),
          plot_ui("pl_box"), uiOutput("tx_box"),
          h4("Histograms"), plot_ui("pl_hist", "520px"),
          h4("Scatter plot matrix (first 8 selected variables)"), plot_ui("pl_pairs", "620px")),

        tabPanel("Correlation",
          fluidRow(column(5, selectInput("cor_method", "Method", c("pearson", "spearman", "kendall"))),
                   column(7, checkboxInput("cor_order", "Group similar variables together", TRUE))),
          plot_ui("pl_cor", "560px"), uiOutput("tx_cor"),
          table_ui("tb_cor", "Correlation matrix"),
          table_ui("tb_pairs", "All variable pairs, strongest first (with p-values)")),

        tabPanel("Assumptions",
          uiOutput("tx_assume"),
          table_ui("tb_kmo", "KMO sampling adequacy by variable"),
          h4("Multivariate outliers (Mahalanobis distance)"), plot_ui("pl_maha"),
          table_ui("tb_out", "Observations beyond the 97.5% chi-square cut-off"),
          table_ui("tb_norm", "Normality of each variable (Shapiro-Wilk)"),
          table_ui("tb_mardia", "Multivariate normality (Mardia)")),

        tabPanel("PCA",
          uiOutput("pca_ctrl"), uiOutput("tx_pca"),
          table_ui("tb_eig", "Eigenvalues and variance explained"),
          h4("Scree plot"), plot_ui("pl_scree"),
          h4("Parallel analysis"), plot_ui("pl_parallel"),
          table_ui("tb_load", "Loadings (correlation of variable with component)"),
          h4("Variable plot (correlation circle)"), plot_ui("pl_var", "600px"),
          h4("Variable contributions"), plot_ui("pl_contrib"),
          h4("Observation (score) plot"), plot_ui("pl_ind", "560px"),
          h4("Biplot"), plot_ui("pl_biplot", "600px"),
          table_ui("tb_scores", "Component scores (download to use in other work)")),

        tabPanel("Factor Analysis",
          uiOutput("fa_ctrl"), uiOutput("tx_fa"),
          plot_ui("pl_fa"),
          table_ui("tb_fa", "Factor loadings, communality and uniqueness"),
          table_ui("tb_favar", "Variance explained by the factors"),
          table_ui("tb_fascore", "Factor scores")),

        tabPanel("Cluster",
          fluidRow(column(3, selectInput("cl_method", "Method", c("K-means" = "km", "Hierarchical" = "hc"))),
                   column(3, sliderInput("cl_k", "Number of clusters", 2, 10, 3, step = 1)),
                   column(3, conditionalPanel("input.cl_method == 'hc'",
                     selectInput("cl_link", "Linkage", c("Ward" = "ward.D2", "Complete" = "complete",
                                 "Average" = "average", "Single" = "single")))),
                   column(3, conditionalPanel("input.cl_method == 'hc'",
                     selectInput("cl_dist", "Distance", c("euclidean", "manhattan"))))),
          uiOutput("tx_cl"),
          h4("Choosing the number of clusters"), plot_ui("pl_elbow", "340px"),
          h4("Cluster map (first two principal components)"), plot_ui("pl_clmap", "540px"),
          conditionalPanel("input.cl_method == 'hc'", h4("Dendrogram"), plot_ui("pl_dendro", "500px")),
          table_ui("tb_profile", "Cluster profile (means in original units)"),
          h4("Cluster profile heat map (z-scores)"), plot_ui("pl_clheat"),
          table_ui("tb_cross", "Clusters compared with the group variable"),
          table_ui("tb_assign", "Cluster membership")),

        tabPanel("Discriminant",
          uiOutput("tx_lda"),
          plot_ui("pl_lda", "500px"),
          table_ui("tb_ldacoef", "Standardised discriminant coefficients"),
          table_ui("tb_ldamean", "Group means"),
          table_ui("tb_conf", "Confusion matrix: leave-one-out cross-validation (rows = actual)")),

        tabPanel("MANOVA",
          uiOutput("tx_manova"),
          plot_ui("pl_manova"),
          table_ui("tb_manova", "Multivariate tests"),
          table_ui("tb_anova", "Follow-up ANOVA for each variable"),
          table_ui("tb_boxm", "Box's M test (equal covariance matrices)")),

        tabPanel("MDS",
          selectInput("mds_dist", "Distance", c("euclidean", "manhattan", "maximum")),
          uiOutput("tx_mds"), plot_ui("pl_mds", "600px"),
          table_ui("tb_mds", "MDS coordinates")),

        tabPanel("Canonical Corr.",
          helpText("Relates two SETS of variables, for example customer attitudes (X) and behaviour (Y)."),
          uiOutput("cc_ctrl"), uiOutput("tx_cc"),
          plot_ui("pl_cc"),
          table_ui("tb_cc", "Canonical correlations and sequential Wilks tests"),
          table_ui("tb_ccload", "Structure loadings (correlation of variable with its own variate)")),

        tabPanel("Guide",
          h4("Which method should I use?"),
          tags$table(class = "table table-bordered",
            tags$tr(tags$th("Business question"), tags$th("Method")),
            tags$tr(tags$td("Can many variables be summarised by a few?"), tags$td("PCA")),
            tags$tr(tags$td("What hidden factors explain the correlations?"), tags$td("Factor Analysis")),
            tags$tr(tags$td("Which customers or products are alike? (groups unknown)"), tags$td("Cluster")),
            tags$tr(tags$td("Which variables separate known groups, and can we predict the group?"), tags$td("Discriminant")),
            tags$tr(tags$td("Do known groups differ on several outcomes at once?"), tags$td("MANOVA")),
            tags$tr(tags$td("Can we draw a map of similarities?"), tags$td("MDS")),
            tags$tr(tags$td("How are two sets of variables related?"), tags$td("Canonical Correlation"))),
          h4("Preparing your Excel file"),
          tags$ul(tags$li("One table per sheet, starting in cell A1."),
                  tags$li("First row holds column names; no merged cells, totals or notes."),
                  tags$li("Numbers only in numeric columns (no currency symbols or % signs)."),
                  tags$li("Rows with missing values in the selected variables are left out.")))
      )
    )
  )
)


# =============================================================================
# 4. SERVER
# =============================================================================
server <- function(input, output, session) {

  # ---- helpers that create a graph / table together with its download button --
  add_plot <- function(id, fun, w = 10, h = 7) {
    output[[id]] <- renderPlot(fun(), res = 96)
    output[[paste0("dl_", id)]] <- downloadHandler(
      filename = function() paste0(sub("^pl_", "", id), ".png"),
      content = function(file) {
        png(file, width = w, height = h, units = "in", res = 200)
        on.exit(dev.off())
        p <- fun()
        if (inherits(p, "ggplot")) print(p)
      })
  }
  add_table <- function(id, fun, digits = 3, max_rows = 200) {
    output[[id]] <- renderTable(head(fun(), max_rows), digits = digits,
                                striped = TRUE, hover = TRUE, bordered = TRUE, na = "")
    output[[paste0("dl_", id)]] <- downloadHandler(
      filename = function() paste0(sub("^tb_", "", id), ".csv"),
      content = function(file) write.csv(fun(), file, row.names = FALSE))
  }

  output$dl_sample <- downloadHandler(                  # practice workbook for students
    filename = "MVA_Sample_Data.xlsx",
    content = function(file) file.copy("MVA_Sample_Data.xlsx", file))

  # ===========================================================================
  # DATA SOURCE
  # ===========================================================================
  updateSelectizeInput(session, "pkg", selected = "datasets",
    choices = unique(c("datasets", "MASS", "cluster", "psych",
                       if (interactive()) rownames(installed.packages()))))   # online: short list

  pkg_data <- reactive({
    req(input$pkg)
    withProgress(message = "Reading data sets...", package_datasets(input$pkg))
  })

  observeEvent(pkg_data(), {
    ch  <- sort(names(pkg_data()))
    sel <- if ("mtcars" %in% ch) "mtcars" else ch[1]
    updateSelectInput(session, "dset", choices = ch, selected = sel)
    if (length(ch) == 0) showNotification("This package has no suitable numeric data sets.", type = "warning")
  })

  output$sheet_ui <- renderUI({
    req(input$file)
    if (tolower(tools::file_ext(input$file$name)) %in% c("xlsx", "xls")) {
      sheets <- tryCatch(readxl::excel_sheets(input$file$datapath), error = function(e) NULL)
      validate(need(sheets, "This Excel file could not be read."))
      selectInput("sheet", "Sheet", sheets)
    }
  })

  raw <- reactive({
    if (input$source == "r") {
      d <- pkg_data()[[req(input$dset)]]
      req(d)
    } else {
      validate(need(input$file, "Please upload an Excel or CSV file (left panel)."))
      ext <- tolower(tools::file_ext(input$file$name))
      validate(need(ext %in% c("xlsx", "xls", "csv"), "Only .xlsx, .xls and .csv files are accepted."))
      d <- tryCatch({
        if (ext == "csv") {
          read.csv(input$file$datapath, check.names = FALSE, fileEncoding = "UTF-8-BOM")
        } else {
          req(input$sheet %in% readxl::excel_sheets(input$file$datapath))
          as.data.frame(readxl::read_excel(input$file$datapath, sheet = input$sheet,
                                           guess_max = 100000))
        }
      }, error = function(e) {
        if (inherits(e, "shiny.silent.error")) stop(e)
        NULL
      })
      d <- clean_df(d)
      validate(need(usable(d), "The sheet needs at least 5 rows and 2 numeric columns."))
    }
    d
  })

  output$var_ui <- renderUI({
    d    <- raw()
    num  <- names(d)[vapply(d, is.numeric, logical(1))]
    ids  <- num[grepl("(^id$|_id$| id$)", num, ignore.case = TRUE)]   # ID columns
    grp  <- group_candidates(d)
    txt  <- grp[!vapply(d[grp], is.numeric, logical(1))]
    grp0 <- if (length(txt) > 0) txt[1] else "(none)"
    lab  <- names(d)[vapply(d, function(v) (is.character(v) || is.factor(v)) &&
                              !anyDuplicated(v), logical(1))]
    tagList(
      selectizeInput("vars", "Numeric variables to analyse", choices = num,
                     selected = setdiff(num, ids), multiple = TRUE,
                     options = list(plugins = list("remove_button"))),
      selectInput("group", "Group variable (optional)", c("(none)", grp), grp0),
      selectInput("label", "Label for observations", c("(row number)", names(d)),
                  if (length(lab) > 0) lab[1] else "(row number)"))
  })

  # ---- the cleaned data used by every analysis --------------------------------
  sel <- reactive({
    d <- raw()
    req(input$group, input$label)
    req(all(input$vars %in% names(d)),
        input$group == "(none)" || input$group %in% names(d),
        input$label == "(row number)" || input$label %in% names(d))
    vars <- setdiff(input$vars, input$group)           # group is never analysed as a number
    req(all(vapply(d[vars], is.numeric, logical(1))))
    validate(need(length(vars) >= 2, "Select at least 2 numeric variables."))
    X <- d[, vars, drop = FALSE]
    X[] <- lapply(X, function(v) { v <- as.numeric(v); v[!is.finite(v)] <- NA; v })
    g <- if (input$group == "(none)") NULL else d[[input$group]]
    ok <- complete.cases(X)
    if (!is.null(g)) ok <- ok & !is.na(g)
    X <- X[ok, , drop = FALSE]
    validate(need(nrow(X) >= 5, "Fewer than 5 complete rows. Remove variables with many blanks."))
    constant <- vapply(X, function(v) sd(v) == 0, logical(1))
    X <- X[, !constant, drop = FALSE]
    validate(need(ncol(X) >= 2, "At least 2 variables must vary."))
    lab <- if (input$label == "(row number)") seq_len(nrow(d)) else d[[input$label]]
    list(X = X, g = if (is.null(g)) NULL else droplevels(factor(g[ok])),
         lab = as.character(lab[ok]), dropped = sum(!ok), constant = vars[constant])
  })

  Z <- reactive(scale(sel()$X, center = TRUE, scale = input$std))   # prepared matrix

  need_group <- function() {
    s <- sel()
    validate(need(!is.null(s$g), "Choose a Group variable in the left panel to use this method."))
    validate(need(nlevels(s$g) >= 2 && min(table(s$g)) >= 2,
                  "Each group needs at least 2 observations, and there must be 2 or more groups."))
    s
  }

  # ===========================================================================
  # DATA TAB
  # ===========================================================================
  output$data_info <- renderUI({
    s <- sel(); d <- raw()
    explain(sprintf("The data set has %d rows and %d columns.", nrow(d), ncol(d)),
            sprintf("Analysis uses %d rows and %d numeric variables.", nrow(s$X), ncol(s$X)),
            if (s$dropped > 0) sprintf("%d rows were left out because of missing values.", s$dropped),
            if (length(s$constant) > 0) paste("Removed (no variation):", paste(s$constant, collapse = ", ")),
            "Check that coded categories (for example 0/1) are suitable before using them as numbers.")
  })
  add_table("tb_data", function() raw(), max_rows = 100)
  add_table("tb_types", function() { d <- raw()
    data.frame(Column = names(d), Type = vapply(d, function(v) class(v)[1], ""),
               Missing = vapply(d, function(v) sum(is.na(v)), 1L),
               Unique = vapply(d, function(v) length(unique(v)), 1L), row.names = NULL) })

  # ===========================================================================
  # EXPLORE: summary statistics, box plots, histograms, scatter matrix
  # ===========================================================================
  add_table("tb_desc", function() {
    X <- sel()$X
    m <- t(sapply(X, function(v) { z <- (v - mean(v)) / sd(v)
      c(n = length(v), Mean = mean(v), SD = sd(v), Min = min(v), Q1 = unname(quantile(v, .25)),
        Median = median(v), Q3 = unname(quantile(v, .75)), Max = max(v),
        Skew = mean(z^3), Excess_Kurtosis = mean(z^4) - 3) }))
    out <- with_names(m); out$n <- as.integer(out$n)
    out
  })

  long <- function(X) data.frame(Variable = factor(rep(names(X), each = nrow(X)), names(X)),
                                 Value = unlist(X, use.names = FALSE))

  add_plot("pl_box", function() {
    s <- sel(); X <- s$X
    if (input$box_std) X <- as.data.frame(scale(X), optional = TRUE)
    names(X) <- names(s$X)
    L <- long(X)
    if (input$box_grp && !is.null(s$g)) {
      L$Group <- rep(s$g, ncol(X))
      ggplot(L, aes(Group, Value, fill = Group)) + geom_boxplot() +
        facet_wrap(~Variable, scales = "free_y") + scale_fill_manual(values = pal(nlevels(s$g))) +
        labs(title = "Box plots by group", x = NULL,
             y = if (input$box_std) "Standardised value" else "Value") +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
    } else {
      ggplot(L, aes(Variable, Value, fill = Variable)) + geom_boxplot(show.legend = FALSE) +
        scale_fill_manual(values = pal(ncol(X))) +
        labs(title = "Box plots", x = NULL, y = if (input$box_std) "Standardised value" else "Value") +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
    }
  })

  output$tx_box <- renderUI({
    X <- sel()$X
    n_out <- sapply(X, function(v) length(boxplot.stats(v)$out))
    explain("The line in a box is the median; the box holds the middle 50% of the data.",
            "Points beyond the whiskers are possible outliers. Check them before deleting anything.",
            if (any(n_out > 0)) paste("Variables with possible outliers:",
              paste(sprintf("%s (%d)", names(n_out), n_out)[n_out > 0], collapse = ", "))
            else "No variable shows outliers by the box plot rule.")
  })

  add_plot("pl_hist", function() {
    X <- sel()$X
    ggplot(long(X), aes(Value, fill = Variable)) +
      geom_histogram(bins = 20, colour = "white", show.legend = FALSE) +
      facet_wrap(~Variable, scales = "free") + scale_fill_manual(values = pal(ncol(X))) +
      labs(title = "Distribution of each variable", y = "Count", x = NULL)
  })

  add_plot("pl_pairs", function() {
    s <- sel(); X <- s$X[, seq_len(min(8, ncol(s$X))), drop = FALSE]
    cl <- if (is.null(s$g)) teal else pal(nlevels(s$g))[s$g]
    pairs(X, col = adjustcolor(cl, 0.7), pch = 19, gap = 0.4)
    invisible(NULL)
  }, 10, 10)

  # ===========================================================================
  # CORRELATION
  # ===========================================================================
  R <- reactive(cor(sel()$X, method = input$cor_method))

  pair_table <- reactive({
    X <- sel()$X; r <- R(); ij <- which(upper.tri(r), arr.ind = TRUE)
    p <- apply(ij, 1, function(k) suppressWarnings(
      cor.test(X[[k[1]]], X[[k[2]]], method = input$cor_method)$p.value))
    out <- data.frame(Variable_1 = rownames(r)[ij[, 1]], Variable_2 = colnames(r)[ij[, 2]],
                      Correlation = r[ij], p_value = fmt_p(p))
    out[order(-abs(out$Correlation)), ]
  })

  add_plot("pl_cor", function() {
    r <- R()
    ord <- if (input$cor_order && ncol(r) > 2) hclust(as.dist(1 - r))$order else seq_len(ncol(r))
    v <- colnames(r)[ord]
    L <- data.frame(x = factor(rep(colnames(r), each = nrow(r)), v),
                    y = factor(rep(rownames(r), ncol(r)), rev(v)), r = as.vector(r))
    p <- ggplot(L, aes(x, y, fill = r)) + geom_tile(colour = "white") + heat_fill +
      coord_equal() + labs(title = "Correlation heat map", x = NULL, y = NULL, fill = "r") +
      theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "right")
    if (ncol(r) <= 15) p <- p + geom_text(aes(label = sprintf("%.2f", r)), size = 3.4)
    p
  }, 9, 8)

  add_table("tb_cor", function() with_names(R()), digits = 2)
  add_table("tb_pairs", pair_table)

  output$tx_cor <- renderUI({
    pt <- pair_table(); r <- R(); off <- abs(r[upper.tri(r)])
    top <- head(pt, 3)
    explain("Teal = positive relationship, coral = negative; darker means stronger.",
      paste("Strongest pairs:", paste(sprintf("%s & %s (%.2f)", top$Variable_1, top$Variable_2,
                                              top$Correlation), collapse = "; ")),
      sprintf("%.0f%% of the pairs have |r| above 0.30.", 100 * mean(off > 0.30)),
      if (mean(off > 0.30) < 0.3) "Correlations are mostly weak, so PCA or factor analysis may add little.",
      "Correlation does not prove that one variable causes another.")
  })

  # ===========================================================================
  # ASSUMPTIONS: KMO, Bartlett, outliers, normality
  # ===========================================================================
  suit <- reactive({
    X <- sel()$X; r <- cor(X)
    if (nrow(X) <= ncol(X) || qr(r)$rank < ncol(r)) return(NULL)   # singular matrix
    list(kmo = psych::KMO(r), bart = psych::cortest.bartlett(r, n = nrow(X)), det = det(r))
  })

  output$tx_assume <- renderUI({
    s <- suit()
    if (is.null(s)) return(explain(paste("KMO and Bartlett cannot be computed: there are too few rows,",
      "or some variables are exact combinations of others. Remove redundant variables.")))
    k <- s$kmo$MSA
    word <- c("unacceptable", "poor", "mediocre", "middling", "very good", "excellent")[
      findInterval(k, c(0.5, 0.6, 0.7, 0.8, 0.9)) + 1]
    explain(sprintf("Overall KMO = %.2f (%s). Values of 0.60 or more are usually acceptable.", k, word),
      sprintf("Bartlett's test: chi-square = %.2f, df = %.0f, p %s.", s$bart$chisq, s$bart$df,
              if (s$bart$p.value < 0.001) "< 0.001" else paste("=", fmt_p(s$bart$p.value))),
      if (s$bart$p.value < 0.05) "The variables are significantly correlated, so data reduction is sensible."
      else "No clear correlation structure was detected; be careful with PCA and factor analysis.",
      sprintf("Determinant of the correlation matrix = %.3g (very close to 0 signals multicollinearity).", s$det))
  })

  add_table("tb_kmo", function() { s <- suit(); validate(need(s, "Not available."))
    data.frame(Variable = names(s$kmo$MSAi), KMO = unname(s$kmo$MSAi)) })

  maha <- reactive({
    X <- as.matrix(sel()$X)
    d <- tryCatch(mahalanobis(X, colMeans(X), cov(X)), error = function(e) NULL)
    validate(need(d, "Mahalanobis distance needs more rows than variables and no redundant variables."))
    list(d = d, cut = qchisq(0.975, ncol(X)), p = ncol(X))
  })

  add_plot("pl_maha", function() {
    m <- maha(); o <- order(m$d)
    D <- data.frame(q = qchisq(ppoints(length(m$d)), m$p), d = m$d[o], lab = sel()$lab[o])
    D$flag <- D$d > m$cut
    ggplot(D, aes(q, d)) + geom_abline(slope = 1, intercept = 0, colour = "grey60", linetype = 2) +
      geom_point(aes(colour = flag), size = 2.2) +
      geom_text_repel(data = tail(D[D$flag, ], 10), aes(label = lab), size = 3.2) +
      scale_colour_manual(values = c("FALSE" = teal, "TRUE" = coral), guide = "none") +
      labs(title = "Chi-square Q-Q plot", subtitle = "Points far above the line are unusual",
           x = "Expected chi-square quantile", y = "Squared Mahalanobis distance")
  })

  add_table("tb_out", function() {
    m <- maha(); i <- which(m$d > m$cut); i <- i[order(-m$d[i])]
    data.frame(Observation = sel()$lab[i], Distance_squared = m$d[i], Cut_off = rep(m$cut, length(i)))
  })

  add_table("tb_norm", function() {
    X <- sel()$X
    res <- lapply(X, function(v) { if (length(v) > 5000) v <- v[round(seq(1, length(v), length.out = 5000))]
      shapiro.test(v) })
    p <- sapply(res, function(h) h$p.value)
    data.frame(Variable = names(X), W = sapply(res, function(h) unname(h$statistic)), p_value = fmt_p(p),
               Conclusion = ifelse(p < 0.05, "Departs from normal", "No clear departure"), row.names = NULL)
  })

  add_table("tb_mardia", function() {
    X <- sel()$X
    if (nrow(X) > 2000) { set.seed(1); X <- X[sample(nrow(X), 2000), ] }
    m <- tryCatch({ pdf(NULL); on.exit(dev.off()); psych::mardia(X, plot = FALSE) }, error = function(e) NULL)
    validate(need(m, "Mardia's test could not be computed for these variables."))
    data.frame(Measure = c("Skewness", "Kurtosis"), Estimate = c(m$b1p, m$b2p),
               Statistic = c(m$skew, m$kurtosis), p_value = fmt_p(c(m$p.skew, m$p.kurt)))
  })

  # ===========================================================================
  # PRINCIPAL COMPONENT ANALYSIS
  # ===========================================================================
  pca <- reactive({
    X <- sel()$X
    fit <- prcomp(X, center = TRUE, scale. = input$std)
    for (j in seq_len(ncol(fit$rotation))) {          # fix the arbitrary signs
      if (fit$rotation[which.max(abs(fit$rotation[, j])), j] < 0) {
        fit$rotation[, j] <- -fit$rotation[, j]; fit$x[, j] <- -fit$x[, j]
      }
    }
    keep <- which(fit$sdev > 1e-8 * fit$sdev[1])       # drop empty components
    ev  <- fit$sdev[keep]^2
    sc  <- fit$x[, keep, drop = FALSE]
    list(sc = sc, V = fit$rotation[, keep, drop = FALSE], ev = ev, pct = 100 * ev / sum(fit$sdev^2),
         L = cor(X, sc))                              # loadings = correlations
  })

  parallel <- reactive({                              # Horn's parallel analysis
    X <- sel()$X; n <- nrow(X); p <- ncol(X); set.seed(2026)
    sims <- replicate(if (n * p > 20000) 50 else 300,
      eigen(cor(matrix(rnorm(n * p), n, p)), symmetric = TRUE, only.values = TRUE)$values)
    obs <- eigen(cor(X), symmetric = TRUE, only.values = TRUE)$values
    rnd <- apply(sims, 1, quantile, 0.95)
    list(obs = obs, rnd = rnd, k = sum(cumprod(obs > rnd)))
  })

  output$pca_ctrl <- renderUI({
    P <- pca(); m <- length(P$ev); pcs <- paste0("PC", seq_len(m))
    validate(need(m >= 2, "At least 2 independent variables are needed for PCA."))
    k0 <- max(2, min(m, if (input$std) sum(P$ev > 1) else which(cumsum(P$pct) >= 80)[1]))
    fluidRow(
      column(4, sliderInput("pc_k", "Components to keep", 1, m, k0, step = 1)),
      column(2, selectInput("pc_x", "Horizontal axis", pcs, "PC1")),
      column(2, selectInput("pc_y", "Vertical axis", pcs, "PC2")),
      column(4, br(), checkboxInput("pc_lab", "Label observations", nrow(sel()$X) <= 60)))
  })

  axes <- reactive({
    P <- pca(); req(input$pc_x %in% colnames(P$sc), input$pc_y %in% colnames(P$sc))
    i <- match(c(input$pc_x, input$pc_y), colnames(P$sc))
    list(i = i, lab = sprintf("%s (%.1f%%)", colnames(P$sc)[i], P$pct[i]))
  })

  output$tx_pca <- renderUI({
    P <- pca(); k <- min(req(input$pc_k), length(P$ev))
    describe <- lapply(seq_len(min(k, 4)), function(j) {
      l <- sort(P$L[, j], decreasing = TRUE)
      f <- function(v) if (length(v)) paste(sprintf("%s (%.2f)", names(v), v), collapse = ", ") else "none"
      sprintf("PC%d (%.1f%%): high scores go with HIGH %s and LOW %s.", j, P$pct[j],
              f(l[l >= 0.5]), f(rev(l[l <= -0.5])))
    })
    do.call(explain, c(list(
      sprintf("Keeping %d components explains %.1f%% of the total variance.", k, sum(P$pct[seq_len(k)])),
      if (input$std) sprintf("Kaiser rule (eigenvalue above 1) suggests %d; parallel analysis suggests %d.",
                             sum(P$ev > 1), parallel()$k)
      else "Data are NOT standardised: variables with large units can dominate the components."),
      describe,
      list("Only loadings of 0.50 or more are listed. Name each component from these variables.")))
  })

  add_table("tb_eig", function() { P <- pca()
    data.frame(Component = colnames(P$sc), Eigenvalue = P$ev, Percent = P$pct, Cumulative = cumsum(P$pct)) })

  add_plot("pl_scree", function() {
    P <- pca(); D <- data.frame(PC = factor(colnames(P$sc), colnames(P$sc)), pct = P$pct)
    D <- head(D, 15)
    ggplot(D, aes(PC, pct)) + geom_col(fill = teal) +
      geom_line(aes(group = 1), colour = coral, linewidth = 1) + geom_point(colour = coral, size = 3) +
      geom_text(aes(label = sprintf("%.1f%%", pct)), vjust = -1, size = 3.5) +
      scale_y_continuous(limits = c(0, max(D$pct) * 1.15)) +
      labs(title = "Scree plot", subtitle = "Look for the 'elbow' where the line flattens",
           x = NULL, y = "Variance explained (%)")
  })

  add_plot("pl_parallel", function() {
    a <- parallel(); m <- length(a$obs)
    D <- data.frame(PC = rep(seq_len(m), 2), Eigenvalue = c(a$obs, a$rnd),
                    Source = rep(c("Your data", "Random data (95th percentile)"), each = m))
    ggplot(D, aes(PC, Eigenvalue, colour = Source, linetype = Source)) +
      geom_line(linewidth = 1.1) + geom_point(size = 3) +
      scale_colour_manual(values = c(coral, teal)) + scale_linetype_manual(values = c(2, 1)) +
      scale_x_continuous(breaks = seq_len(m)) +
      labs(title = "Parallel analysis (correlation matrix)",
           subtitle = "Keep components where your data are above random data", x = "Component")
  })

  add_table("tb_load", function() {
    P <- pca(); k <- min(req(input$pc_k), length(P$ev))
    L <- P$L[, seq_len(k), drop = FALSE]
    with_names(cbind(L, Communality = rowSums(L^2)))
  })

  circle <- data.frame(x = cos(seq(0, 2 * pi, length.out = 200)), y = sin(seq(0, 2 * pi, length.out = 200)))

  add_plot("pl_var", function() {
    P <- pca(); a <- axes()
    D <- data.frame(v = rownames(P$L), x = P$L[, a$i[1]], y = P$L[, a$i[2]])
    D$q <- D$x^2 + D$y^2
    ggplot(D) + geom_path(data = circle, aes(x, y), colour = "grey70") +
      geom_hline(yintercept = 0, linetype = 2, colour = "grey60") +
      geom_vline(xintercept = 0, linetype = 2, colour = "grey60") +
      geom_segment(aes(0, 0, xend = x, yend = y, colour = q), linewidth = 1,
                   arrow = arrow(length = unit(0.22, "cm"))) +
      geom_text_repel(aes(x, y, label = v, colour = q), fontface = "bold", max.overlaps = Inf) +
      scale_colour_gradientn(colours = c(plum, gold, coral), name = "Quality (cos2)") +
      coord_equal(xlim = c(-1.1, 1.1), ylim = c(-1.1, 1.1)) +
      labs(title = "Variable plot", x = a$lab[1], y = a$lab[2]) + theme(legend.position = "right")
  }, 9, 8)

  add_plot("pl_contrib", function() {
    P <- pca(); a <- axes()
    D <- do.call(rbind, lapply(unique(a$i), function(j) data.frame(
      Variable = rownames(P$V), Component = colnames(P$sc)[j], pct = 100 * P$V[, j]^2)))
    ggplot(D, aes(reorder(Variable, pct), pct, fill = Component)) + geom_col(show.legend = FALSE) +
      geom_hline(yintercept = 100 / nrow(P$V), linetype = 2, colour = navy) + coord_flip() +
      facet_wrap(~Component) + scale_fill_manual(values = c(teal, coral)) +
      labs(title = "Contribution of variables (%)", subtitle = "Dashed line = average contribution",
           x = NULL, y = "Contribution (%)")
  })

  score_df <- reactive({
    P <- pca(); a <- axes(); s <- sel()
    D <- data.frame(x = P$sc[, a$i[1]], y = P$sc[, a$i[2]], lab = s$lab)
    D$Group <- if (is.null(s$g)) factor("All") else s$g
    D
  })

  score_base <- function() {
    D <- score_df(); a <- axes()
    p <- ggplot(D, aes(x, y)) +
      geom_hline(yintercept = 0, linetype = 2, colour = "grey60") +
      geom_vline(xintercept = 0, linetype = 2, colour = "grey60") +
      geom_point(aes(colour = Group), size = 2.4, alpha = 0.85) +
      scale_colour_manual(values = pal(nlevels(D$Group))) +
      labs(x = a$lab[1], y = a$lab[2])
    if (is.null(sel()$g)) p <- p + guides(colour = "none")
    if (isTRUE(input$pc_lab)) p <- p + geom_text_repel(aes(label = lab, colour = Group),
                                  size = 3.2, show.legend = FALSE, max.overlaps = 20, seed = 1)
    p
  }
  add_plot("pl_ind", function() score_base() + ggtitle("Observation plot"), 10, 8)

  add_plot("pl_biplot", function() {
    P <- pca(); a <- axes(); D <- score_df()
    A <- data.frame(v = rownames(P$L), x = P$L[, a$i[1]], y = P$L[, a$i[2]])
    f <- 0.9 * max(abs(c(D$x, D$y))) / max(abs(c(A$x, A$y)))    # stretch arrows to fit
    A$x <- A$x * f; A$y <- A$y * f
    score_base() +
      geom_segment(data = A, aes(0, 0, xend = x, yend = y), colour = navy,
                   arrow = arrow(length = unit(0.2, "cm"))) +
      geom_label_repel(data = A, aes(x, y, label = v), colour = navy, fontface = "bold", size = 3.4,
                       seed = 2, max.overlaps = Inf) +
      ggtitle("Biplot: observations (points) and variables (arrows)")
  }, 10, 8)

  add_table("tb_scores", function() {
    P <- pca(); k <- min(req(input$pc_k), length(P$ev)); s <- sel()
    out <- data.frame(Observation = s$lab, P$sc[, seq_len(k), drop = FALSE])
    if (!is.null(s$g)) out$Group <- s$g
    out
  })

  # ===========================================================================
  # EXPLORATORY FACTOR ANALYSIS
  # ===========================================================================
  output$fa_ctrl <- renderUI({
    p <- ncol(sel()$X)
    mx <- max(1, floor((2 * p + 1 - sqrt(8 * p + 1)) / 2))   # largest identifiable model
    validate(need(p >= 3, "Factor analysis needs at least 3 variables."))
    fluidRow(
      column(4, sliderInput("fa_n", "Number of factors", 1, max(2, mx),
                            min(mx, max(1, parallel()$k)), step = 1)),
      column(4, selectInput("fa_rot", "Rotation", c("varimax", "promax", "none"))),
      column(4, selectInput("fa_fm", "Estimation", c("Minimum residual" = "minres",
                            "Maximum likelihood" = "ml", "Principal axis" = "pa"))))
  })

  fa <- reactive({
    X <- sel()$X; p <- ncol(X); n <- req(input$fa_n)
    validate(need(p >= 3, "Factor analysis needs at least 3 variables."),
             need(!is.null(suit()), "Factor analysis needs more rows than variables and no redundant variables."),
             need(((p - n)^2 - (p + n)) / 2 >= 0, "Too many factors for this number of variables. Choose fewer."))
    f <- tryCatch(suppressWarnings(suppressMessages(
      psych::fa(X, nfactors = n, rotate = input$fa_rot, fm = input$fa_fm, scores = "regression"))),
      error = function(e) NULL)
    validate(need(f, "The model did not converge. Try fewer factors or another estimation method."))
    L <- unclass(f$loadings); colnames(L) <- paste0("F", seq_len(ncol(L)))
    list(f = f, L = L)
  })

  add_plot("pl_fa", function() {
    L <- fa()$L
    D <- data.frame(v = factor(rep(rownames(L), ncol(L)), rev(rownames(L))),
                    Factor = rep(colnames(L), each = nrow(L)), l = as.vector(L))
    ggplot(D, aes(Factor, v, fill = l)) + geom_tile(colour = "white", linewidth = 1) +
      geom_text(aes(label = sprintf("%.2f", l))) +
      scale_fill_gradient2(low = coral, mid = "white", high = teal, limits = c(-1, 1),
                           oob = function(x, range) pmin(pmax(x, range[1]), range[2])) +
      labs(title = "Factor loadings", x = NULL, y = NULL, fill = "Loading") + theme(legend.position = "right")
  })

  add_table("tb_fa", function() { a <- fa()
    with_names(cbind(a$L, Communality = a$f$communality, Uniqueness = a$f$uniquenesses)) })

  add_table("tb_favar", function() { v <- fa()$f$Vaccounted
    colnames(v) <- paste0("F", seq_len(ncol(v))); with_names(v, "Measure") })

  add_table("tb_fascore", function() { a <- fa(); s <- a$f$scores
    validate(need(s, "Scores are not available.")); colnames(s) <- colnames(a$L)
    data.frame(Observation = sel()$lab, s) })

  output$tx_fa <- renderUI({
    a <- fa(); L <- a$L
    items <- lapply(seq_len(ncol(L)), function(j) {
      v <- rownames(L)[abs(L[, j]) >= 0.5]
      sprintf("F%d is defined mainly by: %s.", j,
              if (length(v)) paste(sprintf("%s (%.2f)", v, L[v, j]), collapse = ", ") else "no loading of 0.50 or more")
    })
    low <- rownames(L)[a$f$communality < 0.4]
    do.call(explain, c(items, list(
      if (length(low)) paste("Low communality (poorly explained):", paste(low, collapse = ", ")),
      if (any(a$f$uniquenesses < 0.005)) "Warning: a Heywood case (uniqueness near 0) suggests an unstable solution. Try fewer factors.",
      if (isTRUE(a$f$dof > 0)) sprintf("Root mean square residual = %.3f (smaller is better; below 0.08 is good).", a$f$rms),
      "PCA summarises total variance; factor analysis models only the variance that variables share.")))
  })

  # ===========================================================================
  # CLUSTER ANALYSIS
  # ===========================================================================
  Zc <- reactive({
    validate(need(nrow(Z()) <= 5000, "Cluster analysis here is limited to 5,000 rows."))
    Z()
  })

  tree <- reactive(hclust(dist(Zc(), method = input$cl_dist), method = input$cl_link))

  clus <- reactive({
    z <- Zc(); k <- input$cl_k
    validate(need(nrow(unique(z)) > k, "Choose fewer clusters than there are distinct observations."))
    cl <- if (input$cl_method == "km") { set.seed(123); kmeans(z, k, nstart = 25, iter.max = 100)$cluster }
          else cutree(tree(), k)
    factor(unname(cl), levels = seq_len(k))
  })

  sil <- function(cl, d) mean(silhouette(as.integer(cl), d)[, 3])

  add_plot("pl_elbow", function() {
    z <- Zc()
    if (nrow(z) > 2000) { set.seed(1); z <- z[sample(nrow(z), 2000), ] }
    ks <- 2:min(10, nrow(unique(z)) - 1)
    validate(need(length(ks) >= 2, "Too few observations."))
    d <- dist(z)
    res <- sapply(ks, function(k) { set.seed(123); m <- kmeans(z, k, nstart = 25, iter.max = 100)
      c(m$tot.withinss, sil(m$cluster, d)) })
    meas <- c("Within-cluster sum of squares (find the elbow)", "Average silhouette (higher is better)")
    D <- data.frame(k = rep(ks, 2), value = c(res[1, ], res[2, ]), m = factor(rep(meas, each = length(ks)), meas))
    ggplot(D, aes(k, value, colour = m)) + geom_line(linewidth = 1.1) + geom_point(size = 3) +
      facet_wrap(~m, scales = "free_y") + scale_x_continuous(breaks = ks) +
      scale_colour_manual(values = c(teal, coral), guide = "none") +
      labs(title = "K-means diagnostics", x = "Number of clusters", y = NULL)
  }, 10, 4.5)

  add_plot("pl_clmap", function() {
    f <- prcomp(Zc()); cl <- clus(); pct <- 100 * f$sdev^2 / sum(f$sdev^2)
    D <- data.frame(x = f$x[, 1], y = f$x[, 2], Cluster = cl, lab = sel()$lab)
    p <- ggplot(D, aes(x, y, colour = Cluster)) + geom_point(size = 2.6) +
      scale_colour_manual(values = pal(nlevels(cl)), drop = FALSE) +
      labs(title = "Cluster map", x = sprintf("PC1 (%.1f%%)", pct[1]), y = sprintf("PC2 (%.1f%%)", pct[2]))
    big <- D[D$Cluster %in% names(which(table(D$Cluster) > 3)), ]
    if (nrow(big)) p <- p + stat_ellipse(data = big, linewidth = 0.8)
    if (nrow(D) <= 60) p <- p + geom_text_repel(aes(label = lab), size = 3.2, show.legend = FALSE, seed = 1)
    p
  }, 10, 8)

  add_plot("pl_dendro", function() {
    req(input$cl_method == "hc"); h <- tree()
    plot(h, labels = if (length(h$order) <= 100) sel()$lab else FALSE, hang = -1, cex = 0.8,
         main = "Dendrogram", xlab = "", sub = "", col = navy)
    rect.hclust(h, k = input$cl_k, border = pal(input$cl_k))
    invisible(NULL)
  }, 12, 7)

  add_table("tb_profile", function() { X <- sel()$X; cl <- droplevels(clus())
    data.frame(Cluster = levels(cl), Size = as.vector(table(cl)),
               aggregate(X, list(cl), mean)[, -1, drop = FALSE], check.names = FALSE) })

  centres <- reactive({ cl <- droplevels(clus()); z <- scale(sel()$X)
    m <- rowsum(z, cl) / as.vector(table(cl)); m })

  add_plot("pl_clheat", function() {
    m <- centres()
    D <- data.frame(Cluster = rep(rownames(m), ncol(m)),
                    Variable = factor(rep(colnames(m), each = nrow(m)), colnames(m)), z = as.vector(m))
    ggplot(D, aes(Variable, Cluster, fill = z)) + geom_tile(colour = "white", linewidth = 1) +
      geom_text(aes(label = sprintf("%.1f", z))) + scale_fill_gradient2(low = coral, mid = "white", high = teal) +
      labs(title = "How each cluster differs from the overall average", x = NULL, fill = "z-score") +
      theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "right")
  }, 10, 5)

  add_table("tb_cross", function() { s <- sel()
    validate(need(!is.null(s$g), "Select a group variable to compare."))
    t <- table(Cluster = clus(), s$g)
    data.frame(Cluster = rownames(t), as.data.frame.matrix(t), check.names = FALSE) })

  add_table("tb_assign", function() data.frame(Observation = sel()$lab, Cluster = clus()))

  output$tx_cl <- renderUI({
    cl <- clus(); z <- Zc(); m <- centres()
    width <- if (nrow(z) <= 3000) sil(cl, dist(z)) else NA
    desc <- lapply(seq_len(nrow(m)), function(i) {
      hi <- names(which(m[i, ] >= 0.5)); lo <- names(which(m[i, ] <= -0.5))
      sprintf("Cluster %s (%d observations). Clearly above average: %s. Clearly below average: %s.",
              rownames(m)[i], sum(cl == rownames(m)[i]),
              if (length(hi)) paste(hi, collapse = ", ") else "none",
              if (length(lo)) paste(lo, collapse = ", ") else "none")
    })
    do.call(explain, c(list(if (!is.na(width)) sprintf(
      "Average silhouette = %.2f (above 0.50 reasonable structure; 0.25 to 0.50 weak; below 0.25 very weak).", width)),
      desc, list("Give each cluster a business name, then ask what action each group needs.")))
  })

  # ===========================================================================
  # LINEAR DISCRIMINANT ANALYSIS
  # ===========================================================================
  lda_fit <- reactive({
    s <- need_group(); X <- as.matrix(s$X); g <- s$g
    validate(need(nrow(X) > ncol(X) + nlevels(g), "More observations are needed for this many variables."))
    res <- tryCatch({
      fit <- lda(x = X, grouping = g)
      cv  <- lda(x = X, grouping = g, CV = TRUE)$class
      list(fit = fit, cv = cv, sc = predict(fit, X)$x, resub = predict(fit, X)$class)
    }, error = function(e) e$message)
    validate(need(is.list(res), paste("Discriminant analysis failed:", res)))
    res$g <- g; res$X <- X; res
  })

  add_plot("pl_lda", function() {
    a <- lda_fit(); sc <- a$sc; g <- a$g; tr <- 100 * a$fit$svd^2 / sum(a$fit$svd^2)
    if (ncol(sc) == 1) {
      ggplot(data.frame(LD1 = sc[, 1], Group = g), aes(LD1, fill = Group)) + geom_density(alpha = 0.6) +
        scale_fill_manual(values = pal(nlevels(g))) +
        labs(title = "Separation of the groups on the discriminant function")
    } else {
      ggplot(data.frame(LD1 = sc[, 1], LD2 = sc[, 2], Group = g), aes(LD1, LD2, colour = Group)) +
        geom_point(size = 2.5) + scale_colour_manual(values = pal(nlevels(g))) +
        labs(title = "Discriminant map", x = sprintf("LD1 (%.1f%%)", tr[1]), y = sprintf("LD2 (%.1f%%)", tr[2]))
    }
  }, 10, 7)

  add_table("tb_ldacoef", function() { a <- lda_fit()
    dev <- a$X - a$fit$means[as.integer(a$g), ]                       # within-group deviations
    sdw <- sqrt(colSums(dev^2) / (nrow(a$X) - nlevels(a$g)))          # pooled SD
    with_names(a$fit$scaling * sdw) })

  add_table("tb_ldamean", function() with_names(lda_fit()$fit$means, "Group"))

  add_table("tb_conf", function() { a <- lda_fit(); t <- table(a$g, a$cv)
    data.frame(Actual = rownames(t), as.data.frame.matrix(t),
               Percent_correct = 100 * diag(t) / rowSums(t), check.names = FALSE) }, digits = 1)

  output$tx_lda <- renderUI({
    a <- lda_fit(); g <- a$g
    acc <- 100 * mean(a$cv == g, na.rm = TRUE); base <- 100 * max(table(g)) / length(g)
    dev <- a$X - a$fit$means[as.integer(g), ]
    coef1 <- a$fit$scaling[, 1] * sqrt(colSums(dev^2) / (nrow(a$X) - nlevels(g)))
    top <- head(names(sort(abs(coef1), decreasing = TRUE)), 3)
    explain(sprintf("Cross-validated accuracy = %.1f%% (training accuracy = %.1f%%).", acc, 100 * mean(a$resub == g)),
      sprintf("Always guessing the largest group would be correct %.1f%% of the time.", base),
      if (acc <= base) "The model does no better than that simple guess."
      else sprintf("The model improves on that simple guess by %.1f percentage points.", acc - base),
      paste("Largest standardised weights on LD1:", paste(top, collapse = ", ")),
      "Check the per-group accuracy: a high overall figure can hide a poorly predicted small group.")
  })

  # ===========================================================================
  # MANOVA
  # ===========================================================================
  man <- reactive({
    s <- need_group(); Y <- as.matrix(s$X); g <- s$g
    validate(need(nrow(Y) - nlevels(g) >= ncol(Y), "More observations are needed for this many variables."))
    res <- tryCatch({
      fit <- manova(Y ~ g)
      tests <- do.call(rbind, lapply(c("Pillai", "Wilks", "Hotelling-Lawley", "Roy"), function(t) {
        st <- summary(fit, test = t)$stats[1, ]
        data.frame(Test = t, Statistic = st[[2]], Approx_F = st[[3]], df1 = as.integer(st[[4]]),
                   df2 = as.integer(round(st[[5]])), p = st[[6]])
      }))
      list(fit = fit, tests = tests)
    }, error = function(e) e$message)
    validate(need(is.list(res), paste("MANOVA failed:", res)))
    res$Y <- Y; res$g <- g; res
  })

  uni <- reactive({
    m <- man()
    do.call(rbind, lapply(colnames(m$Y), function(v) {
      a <- anova(lm(m$Y[, v] ~ m$g))
      data.frame(Variable = v, F = a[["F value"]][1], p = a[["Pr(>F)"]][1],
                 Partial_eta_squared = a[["Sum Sq"]][1] / sum(a[["Sum Sq"]]))
    }))
  })

  add_table("tb_manova", function() { t <- man()$tests; t$p <- fmt_p(t$p); t })
  add_table("tb_anova", function() { u <- uni()
    u$p_Bonferroni <- fmt_p(pmin(1, u$p * nrow(u))); u$p <- fmt_p(u$p); u })

  add_plot("pl_manova", function() {
    m <- man(); z <- as.data.frame(scale(m$Y), optional = TRUE); n <- nrow(z)
    D <- data.frame(Variable = factor(rep(colnames(m$Y), each = n), colnames(m$Y)),
                    z = unlist(z, use.names = FALSE), Group = rep(m$g, ncol(m$Y)))
    A <- aggregate(z ~ Variable + Group, D, mean)
    ggplot(A, aes(Variable, z, colour = Group, group = Group)) + geom_line(linewidth = 1.1) +
      geom_point(size = 3) + scale_colour_manual(values = pal(nlevels(m$g))) +
      labs(title = "Group mean profiles", x = NULL, y = "Mean (standardised)") +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  }, 10, 6)

  boxm <- reactive({
    m <- man(); Y <- m$Y; g <- m$g; p <- ncol(Y); k <- nlevels(g); n <- as.vector(table(g))
    if (any(n <= p)) return(NULL)
    S <- lapply(split(as.data.frame(Y), g), cov)
    ld <- sapply(S, function(s) { d <- determinant(s); if (d$sign > 0) as.numeric(d$modulus) else -Inf })
    if (any(!is.finite(ld))) return(NULL)
    Sp <- Reduce(`+`, Map(function(s, ni) (ni - 1) * s, S, n)) / (sum(n) - k)
    M  <- (sum(n) - k) * as.numeric(determinant(Sp)$modulus) - sum((n - 1) * ld)
    cc <- (2 * p^2 + 3 * p - 1) / (6 * (p + 1) * (k - 1)) * (sum(1 / (n - 1)) - 1 / (sum(n) - k))
    chi <- M * (1 - cc); df <- p * (p + 1) * (k - 1) / 2
    list(M = M, chi = chi, df = df, p = pchisq(chi, df, lower.tail = FALSE))
  })

  add_table("tb_boxm", function() { b <- boxm()
    validate(need(b, "Box's M needs every group to have more observations than there are variables."))
    data.frame(Box_M = b$M, Chi_square = b$chi, df = as.integer(b$df), p_value = fmt_p(b$p)) })

  output$tx_manova <- renderUI({
    m <- man(); u <- uni(); pil <- m$tests[1, ]; b <- boxm()
    sig <- u$Variable[u$p * nrow(u) < 0.05]
    explain("H0: all groups have the same mean on every variable (taken together).",
      sprintf("Pillai's trace = %.3f, p %s.", pil$Statistic,
              if (pil$p < 0.001) "< 0.001" else paste("=", fmt_p(pil$p))),
      if (pil$p < 0.05) "Reject H0: at least one group differs." else "No significant overall difference between groups.",
      if (length(sig)) paste("Variables that differ after Bonferroni correction:", paste(sig, collapse = ", "))
      else "No single variable differs after Bonferroni correction.",
      if (!is.null(b) && b$p < 0.001) "Box's M is highly significant: covariance matrices differ. Rely on Pillai's trace (Box's M is very sensitive)."
      else "Also check normality and outliers on the Assumptions tab.")
  })

  # ===========================================================================
  # MULTIDIMENSIONAL SCALING
  # ===========================================================================
  mds <- reactive({
    z <- Zc()
    m <- suppressWarnings(cmdscale(dist(z, method = input$mds_dist), k = 2, eig = TRUE))
    validate(need(ncol(m$points) == 2, "A two-dimensional map is not possible for these data."))
    m
  })

  add_plot("pl_mds", function() {
    m <- mds(); s <- sel()
    D <- data.frame(x = m$points[, 1], y = m$points[, 2], lab = s$lab)
    D$Group <- if (is.null(s$g)) factor("All") else s$g
    p <- ggplot(D, aes(x, y, colour = Group)) + geom_point(size = 2.5) +
      scale_colour_manual(values = pal(nlevels(D$Group))) + coord_equal() +
      labs(title = "MDS perceptual map", subtitle = "Points close together are similar",
           x = "Dimension 1", y = "Dimension 2")
    if (is.null(s$g)) p <- p + guides(colour = "none")
    if (nrow(D) <= 60) p <- p + geom_text_repel(aes(label = lab), size = 3.2, show.legend = FALSE, seed = 1)
    p
  }, 10, 8)

  add_table("tb_mds", function() data.frame(Observation = sel()$lab, Dim1 = mds()$points[, 1], Dim2 = mds()$points[, 2]))

  output$tx_mds <- renderUI({
    g <- mds()$GOF[1]
    explain(sprintf("Goodness of fit of the 2-D map = %.1f%% (closer to 100%% is better).", 100 * g),
      "Distances between points matter; the direction of the axes is arbitrary.",
      if (input$mds_dist == "euclidean") "With Euclidean distance, this map matches the PCA score plot (apart from flips).")
  })

  # ===========================================================================
  # CANONICAL CORRELATION
  # ===========================================================================
  output$cc_ctrl <- renderUI({
    v <- names(sel()$X)
    validate(need(length(v) >= 4, "Select at least 4 numeric variables (2 for each set)."))
    h <- floor(length(v) / 2)
    fluidRow(column(6, selectizeInput("cc_x", "Set X", v, v[seq_len(h)], multiple = TRUE)),
             column(6, selectizeInput("cc_y", "Set Y", v, v[-seq_len(h)], multiple = TRUE)))
  })

  cc <- reactive({
    d <- sel()$X
    validate(need(ncol(d) >= 4, "Select at least 4 numeric variables (2 for each set)."))
    req(all(c(input$cc_x, input$cc_y) %in% names(d)))
    validate(need(length(input$cc_x) >= 2 && length(input$cc_y) >= 2, "Each set needs at least 2 variables."),
             need(!any(input$cc_x %in% input$cc_y), "A variable cannot be in both sets."))
    X <- as.matrix(d[input$cc_x]); Y <- as.matrix(d[input$cc_y])
    n <- nrow(X); p <- ncol(X); q <- ncol(Y)
    validate(need(n > p + q + 1, "More observations are needed."),
             need(qr(scale(X))$rank == p && qr(scale(Y))$rank == q, "Remove redundant variables from the sets."))
    f <- cancor(X, Y); k <- length(f$cor); r <- pmin(f$cor, 1)
    U <- sweep(X, 2, f$xcenter) %*% f$xcoef[, seq_len(k), drop = FALSE]
    V <- sweep(Y, 2, f$ycenter) %*% f$ycoef[, seq_len(k), drop = FALSE]
    lam <- sapply(seq_len(k), function(i) prod(1 - r[i:k]^2))          # Wilks' lambda
    chi <- -(n - 1 - (p + q + 1) / 2) * log(lam)                       # Bartlett approximation
    df  <- (p - seq_len(k) + 1) * (q - seq_len(k) + 1)
    LX <- cor(X, U); LY <- cor(Y, V)
    colnames(LX) <- colnames(LY) <- paste0("CV", seq_len(k))
    list(r = r, U = U, V = V, LX = LX, LY = LY,
         tab = data.frame(Function = seq_len(k), Canonical_r = r, r_squared = r^2, Wilks_lambda = lam,
                          Chi_square = chi, df = as.integer(df), p = pchisq(chi, df, lower.tail = FALSE)))
  })

  add_table("tb_cc", function() { t <- cc()$tab; t$p <- fmt_p(t$p); t })
  add_table("tb_ccload", function() { a <- cc()
    out <- with_names(rbind(a$LX, a$LY))
    cbind(Set = rep(c("X", "Y"), c(nrow(a$LX), nrow(a$LY))), out) })

  add_plot("pl_cc", function() {
    a <- cc()
    ggplot(data.frame(U = a$U[, 1], V = a$V[, 1]), aes(U, V)) + geom_point(colour = teal, size = 2.5) +
      geom_smooth(method = "lm", formula = y ~ x, colour = coral, fill = coral, alpha = 0.15) +
      labs(title = "First pair of canonical variates", subtitle = sprintf("Canonical correlation = %.3f", a$r[1]),
           x = "Variate from set X", y = "Variate from set Y")
  }, 8, 6)

  output$tx_cc <- renderUI({
    a <- cc()
    top <- function(L) paste(sprintf("%s (%.2f)", rownames(L), L[, 1])[order(-abs(L[, 1]))][seq_len(min(3, nrow(L)))], collapse = ", ")
    explain(sprintf("The first canonical correlation is %.3f: the two sets share %.1f%% of variance on this pair.",
                    a$r[1], 100 * a$r[1]^2),
      sprintf("%d function(s) are significant at 0.05 (sequential tests).", sum(cumprod(a$tab$p < 0.05))),
      paste("Set X is represented mainly by:", top(a$LX)),
      paste("Set Y is represented mainly by:", top(a$LY)),
      "The shared variance above refers to the two variates, not to all the original variables.")
  })
}

shinyApp(ui, server)
