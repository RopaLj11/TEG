function(input, output, session) {
    observe({
        if (input$quit == 1) {
            stopApp()
        }
    })
    limits <- reactive({
        if (!is.null(DNlimits)) {
            DNlimits
        }
        else if (is.null(input$limits)) {
            get_range(model)
        }
        else {
            if (input$limits) {
                c(input$lxlim, input$uxlim)
            }
            else {
                attr(spec_list, "range")
            }
        }
    })
    output$all_vars_ui <- renderUI(make_input_panel(spec_list, 
        DNlimits, covariate = covariate, prefix_input_id = "var_"))
    history_log <- reactiveValues(data = data.frame())
    new_data <- eventReactive(input$predict, get_input_data(spec_list, 
        prefix_input_id = "var_", input))
    augmented_data <- eventReactive(input$predict, tryCatch({
        get_pred(model = model, new_data = new_data(), clevel = clevel, 
            ptype = ptype)
    }, error = function(e) {
        showNotification(paste("Error in prediction:", e$message), 
            type = "error")
        later(function() {
            stopApp()
        })
    }))
    observeEvent(augmented_data(), history_log$data <- rbind(history_log$data, 
        augmented_data()))
    output$pred_table <- renderTable(history_log$data, digits = 4)
    output$pred_plot <- renderPlotly(gen_pred_plotly(pred_data = history_log$data, 
        limits = limits(), clevel = clevel, DNxlab = DNxlab, 
        DNylab = DNylab))
    output$summary <- renderPrint(get_summary(model))
}
