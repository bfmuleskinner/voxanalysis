server <- function(input, output, session) {
  
  session$onSessionEnded(function() {
    stopApp()
  })
  
  scoreDataRaw <- reactive({
    df <- as.data.frame(input$sample) %>% mutate_all(as.numeric)
    if (any(df < 0 | df > 1)) {
      validate('All values in the matrix should be either 0 or 1!') 
    }
    # remove NA rows
    df <- df[complete.cases(df),]
    print(t(df))
    data.frame(t(df))
  })
  
  scoreData <- reactive({
    scoreDataRaw() %>% 
      mutate(Total = rowSums(.)) %>% 
      tibble::rownames_to_column("Category")
  })
  
  cochranData <- reactive({
    scoreDataRaw() %>% 
      tibble::rownames_to_column("Category") %>%
      pivot_longer(-"Category") %>%
      `colnames<-`(c("Category", "Person", "Response")) %>%
      mutate(Category = as.factor(Category)) %>%
      mutate(Response = ifelse(Response == 0, "No", "Yes"))
  })
  
  score <- reactive({
    vox       <- scoreDataRaw()
    totalSum  <- sum(apply(vox, 1, FUN = function(x) sum(x)))
    average   <- 100 / nrow(vox)
    fractions <- apply(vox, 1, FUN = function(x) 100 * (sum(x)/totalSum))
    nom       <- sum(unlist(lapply(fractions, FUN = function(x) min(x, average))))
    denom     <- sum(unlist(lapply(fractions, FUN = function(x) max(x, average))))
    round(nom / denom, 2)
  })
  
  output$scoreText <- renderPrint({
    paste("Verbal Behavior SCoRE: ", score())
  })
  
  scorePlot <- reactive({
    df <- scoreData()
    plot_ly(df, labels = ~Category, values = ~Total, type = 'pie') %>%
      layout(title = 'CLEaR Speech')
  })
  
  output$scorePlot <- renderPlotly({
    scorePlot()
  })
  
  cochranPlot <- reactive({
    data <- cochranData()
    table <- xtabs(~ Response + Category, data = data)
    barplot(table,
            main = "Language Distibution",
            xlab = "Domain",
            ylab = "Number of responses",
            beside = TRUE,
            ylim = c(0,12),
            cex.names = 0.8,
            cex.axis = 0.8,
            legend.text = c("SΔ","SD"),
            args.legend = list(x = "topright",
                               cex = 0.8,
                               bty = "n"))
  })
  
  output$cochranPlot <- renderPlot({
    cochranPlot()
  })
  
  cochranQTest <- reactive({
    data <- cochranData()
    cochran.qtest(Response ~ Category | Person, data,
                  p.method = "bonferroni")
  })
  
  output$cochranOutput <- renderPrint({
    cochranQTest()
  })
  
  dunnTest <- reactive({
    data <- cochranData()
    dunn_test(data, Response ~ Category,
              p.adjust.method = 'bonferroni')
  })
  
  output$dunnOutputUI <- renderUI({
    result <- tagList()
    conchranResult <- cochranQTest()
    if (conchranResult$p.value <= .05) {
      result <- tagList(verbatimTextOutput("dunnOutput"))
    }
    result
  })
  
  output$dunnOutput <- renderPrint({
    dunnTest()
  })
  
  momentPlot <- reactive({
    df      <- scoreDataRaw()
    amounts <- apply(df, 1, FUN = function(x) sum(x))
    # normalize
    amounts <- (12 / ncol(df)) * amounts
    plot_ly(r = amounts,
            mode = 'markers',
            theta = rownames(df),
            type = 'scatterpolar',
            fill = 'toself') %>%
      layout(polar = list(
        angularaxis  = list(
          rotation = 90,
          direction = "clockwise"
        )),
        title = '') # insert title here
  })
  
  output$momentPlot <- renderPlotly({
    momentPlot()
  })
  
  dataRowSums <- reactive({
        df  <- scoreDataRaw()*12/ncol(scoreDataRaw())
        rowSums(df)
  })
  
  xbar <- reactive({
    rowSums <- dataRowSums()
    ((0.5*abs(rowSums[2])*abs(rowSums[1]))*(rowSums[2]/3))+((0.5*abs(rowSums[4])*abs(rowSums[1]))*(-rowSums[4]/3))+((0.5*abs(rowSums[4])*abs(rowSums[3]))*(-rowSums[4]/3))+((0.5*abs(rowSums[2])*abs(rowSums[3]))*(rowSums[2]/3))
  })
  
  ybar <- reactive({
    rowSums <- dataRowSums()
    ((0.5*abs(rowSums[2])*abs(rowSums[1]))*(rowSums[1]/3))+((0.5*abs(rowSums[4])*abs(rowSums[1]))*(rowSums[1]/3))+((0.5*abs(rowSums[4])*abs(rowSums[3]))*(-rowSums[3]/3))+((0.5*abs(rowSums[2])*abs(rowSums[3]))*(-rowSums[3]/3))
  })
  
  area <- reactive({
    rowSums <- dataRowSums()
    ((0.5*abs(rowSums[2])*abs(rowSums[1]))+((0.5*abs(rowSums[4])*abs(rowSums[1]))+((0.5*abs(rowSums[4])*abs(rowSums[3]))+((0.5*abs(rowSums[2])*abs(rowSums[3]))))))
  })
  
  xcor <- reactive({
    xbar()/area()
  })
  
  ycor <- reactive({
    ybar()/area()
  })
  
  centx <- reactive({
    round(xcor(), 2)
  })
  
  centy <- reactive({
    round(ycor(), 2)
  })
  
  centdis <- reactive({
    round(sqrt(xcor()^2 + ycor()^2), 2)
  })
  
  moment <- reactive({
    round(area() *(12 - centdis()), 2)
  })
  
  output$centroidOutput <- renderText({
    paste0("Centroid: ", centx(), ", ", centy(),
           "\nCentroidal distance (R): ", centdis(),
           "\nFirst moment of area (Q): ", moment())
  })
  
  ## Report generation functionality
  
  report_filename <- reactive({
    current_time <- format(Sys.time(), "%Y.%m.%d_%H.%M")
    paste0(current_time, "_", "_report.pdf")
  })
  
  report_title <- reactive({
    "Verbal Operant Experimental (VOX) Analysis"
  })
  
  report_subtitle <- reactive({
    paste("Speaker:", input$name)
  })
  
  report_header <- reactive({
    result <- list()
    result
  })
  
  calc_age <- reactive({
    result <- 0
    date_of_birth <- input$dob
    date_of_assessment <- input$doa
    if (!is.null(date_of_birth) && !is.null(date_of_birth)) {
      result <- round(time_length(difftime(as.Date(date_of_assessment), as.Date(date_of_birth)), "years"))
    }
    result
  })
  
  report_body <- reactive({
    result <- list()
    age    <- calc_age()
    result <- c(result, paste("Age:", age))
    result <- c(result, paste("Sex:", input$sex))
    result <- c(result, list(paste("##", "1. SCoRE")))
    result <- c(result, paste("Verbal Behavior SCoRE:", score()))
    result <- insert_datatable_report(result, scoreData(), "Input data")
    result <- insert_vertical_space(result, small = TRUE)
    result <- insert_chart(result, scorePlot())
    result <- c(result, list(paste("##", "2. Cochran Q Test")))
    cochran_result <- cochranQTest()
    result <- c(result, paste("Statistic:", as.character(round(cochran_result$statistic, 4))))
    result <- c(result, paste("Parameter:", as.character(cochran_result$parameter)))
    result <- c(result, paste("P value:", as.character(round(cochran_result$p.value, 4))))
    result <- c(result, list(paste("\\pagebreak##", "3. Shape Descriptors")))
    result <- c(result, paste0("Centroid: ", as.character(centx()), ", ", as.character(centy())))
    result <- c(result, paste("Centroidal distance:", as.character(centdis())))
    result <- c(result, paste("First moment of area (Q):", as.character(moment())))
    result <- insert_vertical_space(result, small = TRUE)
    result <- insert_chart(result, momentPlot())
    result
  })
  
  report_footer <- reactive({
    list()
  })
  
  output$report <- downloadHandler(
    filename = function() { report_filename()},
    content  = function(file) {
      shinyjs::disable("report")
      withProgress(message = "Creating report. Please wait...", {
        content <- createReportContent(title         = report_title(),
                                       subtitle      = report_subtitle(),
                                       headerTitle   = "",
                                       headerContent = report_header(),
                                       bodyTitle     = "",
                                       bodyContent   = report_body(),
                                       footerTitle   = "",
                                       footerContent = report_footer(),
                                       aspect        = 1)
        incProgress(0.5)
        createReport(content, file)
      })
      shinyjs::enable("report")
    }
  )
}