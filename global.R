library(shiny) 
library(shinydashboard)
library(shinyMatrix) 
library(plotly)
library(dplyr)
library(tidyr)
library(DT)
library(webshot2)
library(lubridate)
library(RVAideMemoire)
library(geosphere)
library(rstatix)
source("report.R")

n_rows <- 6
data <- matrix(c(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0), 
               nrow = n_rows, 
               ncol = 4, 
               dimnames = list(paste0("Stimulus", seq(1, n_rows)), 
                               c("Tact", "Duplic", "Mand", "Sequelic")))