# Reporting Functionality                         ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# Provides a pdf report for the shiny application

#' Creates a pdf report for given input.
#'
#' @param info report content as a list.
#' @param file the output file.
#'
createReport <- function(info, file) {
  report <- info
  
  #knit
  tmp_md  <- tempfile(fileext = ".md")
  report.md <- knitr::knit(text   = report$rmd,
                           output = tmp_md,
                           envir  = report$envir)
  rmarkdown::render(input         = tmp_md,
                    output_format = "pdf_document",
                    output_file   = file)
  unlink(tmp_md)
}

#' Creates report content.
#'
#' @param title the report title.
#' @param subtitle the  report subtitle.
#' @param headerTitle the header title.
#' @param headerContent the header content.
#' @param bodyTitle the report body title.
#' @param bodyContent the report body content.
#' @param footerTitle the footer title
#' @param footerContent the output file.
#' @param aspect aspect ratio for images in the report.
#' @return a list containing the report content and the reporting environment.
#'
createReportContent <- function(title         = "My report",
                                subtitle      = "My subtitle",
                                headerTitle   = "Header title",
                                headerContent = "",
                                bodyTitle     = "Plots",
                                bodyContent   = "",
                                footerTitle   = "Code Details",
                                footerContent = "",
                                aspect = 1) {
  rpt <- c("---",
           paste0("title: '",    gsub("'", "&apos;", title,    fixed = T), "'"),
           paste0("subtitle: '", gsub("'", "&apos;", subtitle, fixed = T), "'"),
           paste0("output: pdf_document"),
           paste0("header-includes:"),
           paste0("  - \\usepackage[scaled]{helvet}"),
           paste0("  - \\renewcommand\\familydefault{\\sfdefault}"),
           paste0("  - \\usepackage[T1]{fontenc}"),
           paste0("  - \\usepackage{color}"),
           paste0("  - \\definecolor{dark_blue}{RGB}{1,104,155}"),
           paste0("  - \\definecolor{orange}{RGB}{225,112,0}"),
           paste0("  - \\usepackage{fancyhdr}"),
           paste0("  - \\usepackage{booktabs}"),
           paste0("  - \\usepackage{caption}"),
           paste0("  - \\pagestyle{fancy}"),
           paste0("  - \\setlength\\headheight{27.06pt}"),
           paste0("  - \\renewcommand{\\headrulewidth}{2pt}"),
           paste0("  - \\markboth{", sub(" - ", "\\\\\\\\", subtitle), "}{}"),
           paste0("  - \\fancyhead[L]{\\slshape \\rightmark}"),
           "---")
  rpt <- c(rpt, paste("##", headerTitle))
  rpt <- concatenate_report_items(rpt, headerContent, aspect)
  rpt <- c(rpt, paste("##", bodyTitle))
  rpt <- concatenate_report_items(rpt, bodyContent,   aspect)
  rpt <- c(rpt, paste("##", footerTitle))
  rpt <- concatenate_report_items(rpt, footerContent, aspect)
  
  rpt.env <- new.env()
  return(list(rmd = rpt, envir = rpt.env))
}


# -- Supporting functions
concatenate_report_items <- function(source, items, image_ratio = 1) {
  new <- source
  if (!is.null(items)) {
    
    item_names <- names(items)
    counter    <- 1
    for (item in items) {
      
      if (inherits(item, c("reactiveExpr", "function"))) {
        item <- item()
      }
      
      if (!is.null(item)) {
        if (inherits(item, c("character", "htmlcharacter"))) {
          new <- c(new, item)
        }
        else if (inherits(item, c("list"))) {
          markup <- ""
          for (i in seq(1, length(item))) {
            subitem <- item[[i]]
            name    <- names(item)[i]
            if (inherits(subitem, c("character", "htmlcharacter"))) {
              new <- c(new, subitem)
            }
            else if (inherits(subitem, c("htmlwidget"))) {
              subitem_image_md <- get_image_markdown(subitem, width = 3.5, vheight = 250)
              markup <- paste(markup, subitem_image_md)
            }
            else if (inherits(subitem, c("data.frame", "matrix"))) {
              subitem_md <- knitr::kable(subitem, format = "latex", booktabs = TRUE, row.names = FALSE, col.names = NULL)
              if(markup == "") {
                markup <- paste("\\begin{table}[!htb]
                                 \\begin{minipage}{.5\\linewidth}
                                    \\caption*{\\textbf{", name, "}}
                                    \\centering", subitem_md,
                                "\\end{minipage}%")
              } else{
                markup <- paste(markup, "\n",
                                "\\begin{minipage}{.5\\linewidth}
                                    \\centering
                                    \\caption*{\\textbf{", name, "}}", subitem_md,
                                "\\end{minipage}
                                 \\end{table}")
              }
            }
            else {
              warning('sub-lists can contain only character,htmlcharacter, htmlwidget or data.frame items: <',
                      subitem, '> was not included in the output')
            }
          }
          if(markup != "") {
            new <- c(new, markup)
          }
        }
        else if (inherits(item, c("data.frame", "matrix"))) {
          name <- item_names[counter]
          item_md      <- knitr::kable(item, format = "latex", booktabs = TRUE, row.names = FALSE, col.names = NULL)
          table_markup <- paste("\\begin{table}[!htb]
                                 \\begin{minipage}{.5\\linewidth}
                                    \\caption*{\\textbf{", name, "}}
                                    \\centering", item_md,
                                "\\end{minipage}
                           \\end{table}")
          new <- c(new, table_markup)
        }
        else if (inherits(item, c("htmlwidget"))) {
          new <- c(new, get_image_markdown(item))
        }
        else {
          warning('type <', class(item), '> not supported, output skipped')
        }
        new <- c(new, "  ")
      }
      counter <- counter + 1
    }
  }
  return(new)
}

get_image_markdown <- function(item, width = 5, image_ratio = 1, vheight = 140) {
  tmp_html <- tempfile(fileext = ".html")
  tmp_image <- tempfile(fileext = ".png")
  height_adj <- 7/image_ratio
  
  htmlwidgets::saveWidget(item, file=tmp_html)
  webshot2::webshot(tmp_html, file = tmp_image)
  paste0("![](", tmp_image, "){ width=", width, "in height=", height_adj, "in }")
}

insert_vertical_space <- function(result, small = FALSE) {
  if (small) {
    c(result, paste("\\vspace{7px}"))
  } else {
    c(result, paste("\\vspace{35px}"))
  }
}

insert_chart <- function(result, chart) {
  c(result, list(chart))
}

insert_datatable_report <- function(result, df, df_text, small_vspace = FALSE) {
  if(!is.null(df)) {
    tmp_result        <- list(df)
    names(tmp_result) <- df_text
    result            <- insert_vertical_space(result, small_vspace)
    result            <- c(result, tmp_result)
  }
  result
}