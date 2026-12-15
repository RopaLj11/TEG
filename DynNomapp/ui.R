bootstrapPage(fluidPage(titlePanel(DNtitle), sidebarLayout(sidebarPanel(uiOutput("all_vars_ui"), 
    actionButton("predict", "Predict"), br(), br(), helpText("Press Quit to exit the application"), 
    actionButton("quit", "Quit"), br(), br(), tags$small(HTML("Reference:<br>\n\n            Jalali A, Alvarez-Iglesias A, Roshan D, Newell J (2019).\n            <i>Visualising statistical models using dynamic nomograms.<i>\n               PLOS ONE, 14(11): e0225253.\n              <br>\n                  <a href=\"https://doi.org/10.1371/journal.pone.0225253\" target=\"_blank\">\n    https://doi.org/10.1371/journal.pone.0225253\n    </a>"))), 
    mainPanel(tabsetPanel(tabPanel("Graphical Summary", plotlyOutput("pred_plot")), 
        tabPanel("Numerical Summary", tableOutput("pred_table")), 
        tabPanel("Model Summary", verbatimTextOutput("summary")))))))
