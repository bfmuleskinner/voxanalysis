## Verbal Operant Experimental (VOX) Analysis Shiny application

This R shiny application contains VOX Analysis functionality. It allows the user to input data, the resulting tables and plots will be show in the output. Furthermore the output can be downloaded in a report.

### Functionality

* SCoRE tab
* Cochran's Q tab
* Shape Descriptor tab

### Technical

The application consists of:

* ui.R: the user interface (frontend)
* server.R: the backend of the application
* global.R: a file that is automatiically loaded by ui.r and server.R, it contains the initial data definition and import of libraries
* www/style.css: styling for the user interface 
* report.R: contains the code to generate a report
