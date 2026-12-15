get_var_spec <-
function (data) 
{
    stopifnot(is.data.frame(data))
    response <- attr(data, "response")
    regressor <- attr(data, "regressor")
    group <- attr(data, "group")
    offset <- attr(data, "offset")
    xlevels <- attr(data, "xlevels")
    xlevels_name <- names(xlevels)
    model_class <- attr(data, "model_class")
    family <- attr(data, "family")
    covariates <- c(regressor, offset)
    data_class <- attr(data, "data_classes")
    range <- attr(data, "range")
    if (is.null(covariates)) 
        covariates <- names(data)
    specs <- lapply(covariates, function(x) {
        if (is.numeric(data[[x]]) && (x %in% group)) {
            choices <- unique(stats::na.omit(data[[x]]))
            return(list(type = "categorical", choices = choices, 
                default = choices[1]))
        }
        if (x %in% xlevels_name) {
            choices <- unique(stats::na.omit(data[[x]]))
            names(choices) <- xlevels[[x]]
            return(list(type = "categorical", choices = choices, 
                default = choices[1]))
        }
        if (is.numeric(data[[x]]) && !(x %in% xlevels_name)) {
            return(list(type = "numeric", min = round(min(data[[x]], 
                na.rm = TRUE), 2), max = round(max(data[[x]], 
                na.rm = TRUE), 2), default = round(stats::median(data[[x]], 
                na.rm = TRUE), 2)))
        }
        if (is.factor(data[[x]]) && !(x %in% xlevels_name)) {
            return(list(type = "categorical", choices = levels(data[[x]]), 
                default = levels(data[[x]])[1]))
        }
        if (is.character(data[[x]]) && !(x %in% xlevels_name)) {
            choices <- unique(stats::na.omit(data[[x]]))
            return(list(type = "categorical", choices = choices, 
                default = choices[1]))
        }
        if (is.logical(data[[x]])) {
            return(list(type = "categorical", choices = c(TRUE, 
                FALSE), default = TRUE))
        }
        list(type = class(data[[x]])[1])
    })
    names(specs) <- covariates
    specs <- mapply(function(x, y) {
        return(c(name = x, y))
    }, names(specs), specs, SIMPLIFY = FALSE)
    if (any(model_class %in% c("coxph"))) {
        surv_var <- data[[response[[1]]]]
        survival_time_range <- c(min(surv_var, na.rm = TRUE), 
            max(surv_var, na.rm = TRUE))
        survival_time_median <- mean(surv_var, na.rm = TRUE)
        survival_time <- list(survival_time_range = survival_time_range, 
            survival_time_median = survival_time_median)
        attr(specs, "survival_time") <- survival_time
    }
    attr(specs, "response") <- response
    attr(specs, "regressor") <- regressor
    attr(specs, "group") <- group
    attr(specs, "offset") <- offset
    attr(specs, "range") <- range
    attr(specs, "model_class") <- model_class
    attr(specs, "data_classes") <- data_class
    return(specs)
}
make_input_panel <-
function (spec_list, DNlimits, covariate = c("slider", "numeric"), 
    prefix_input_id = "var_") 
{
    stopifnot(is.list(spec_list))
    covariate <- match.arg(covariate)
    model_class <- attr(spec_list, "model_class")
    response_var <- attr(spec_list, "response")
    range <- attr(spec_list, "range")
    group <- attr(spec_list, "group")
    input_control <- lapply(spec_list, function(lt) {
        if (lt$type == "numeric" && covariate == "numeric") {
            return(shiny::numericInput(inputId = paste0(prefix_input_id, 
                lt$name), label = paste(lt$name), value = as.numeric(lt$default), 
                min = as.numeric(lt$min), max = as.numeric(lt$max)))
        }
        if (lt$type == "numeric" && covariate == "slider") {
            return(shiny::sliderInput(inputId = paste0(prefix_input_id, 
                lt$name), label = paste(lt$name), value = as.numeric(lt$default), 
                min = as.numeric(lt$min), max = as.numeric(lt$max)))
        }
        if (lt$type == "categorical" && !(lt$name %in% group)) {
            return(shiny::selectInput(inputId = paste0(prefix_input_id, 
                lt$name), label = paste(lt$name), choices = lt$choices, 
                selected = as.character(lt$default)))
        }
        if (lt$type == "categorical" && (lt$name %in% group)) {
            gr_choices <- c(NA, lt$choices)
            names(gr_choices) <- c("New level", lt$choices)
            return(shiny::selectInput(inputId = paste0(prefix_input_id, 
                lt$name), label = paste(lt$name), choices = gr_choices, 
                selected = gr_choices[1]))
        }
    })
    if (any(model_class %in% c("coxph"))) {
        survival_time_range <- attr(spec_list, "survival_time")$survival_time_range
        survival_time_median <- attr(spec_list, "survival_time")$survival_time_median
        if (covariate == "slider") {
            surv_ui <- list(br(), shiny::checkboxInput("times", 
                "Predicted Survival at this Follow Up:"), shiny::conditionalPanel(condition = "input.times == true", 
                shiny::sliderInput(paste0(prefix_input_id, response_var[1]), 
                  paste(response_var[1]), min = 0, max = survival_time_range[2], 
                  value = survival_time_median)), shiny::checkboxInput("alpha", 
                "Alpha blending (transparency)", value = TRUE))
        }
        else {
            surv_ui <- list(br(), shiny::checkboxInput("times", 
                "Predicted Survival at this Follow Up:"), shiny::conditionalPanel(condition = "input.times == true", 
                shiny::numericInput(paste0(prefix_input_id, response_var[1]), 
                  paste(response_var[1]), min = 0, max = survival_time_range[2], 
                  value = survival_time_median)), shiny::checkboxInput("alpha", 
                "Alpha blending (transparency)", value = TRUE))
        }
        input_control <- shiny::tagList(input_control, surv_ui)
    }
    if (is.null(DNlimits) && !any(model_class %in% c("coxph", 
        "cph"))) {
        setlim <- list(shiny::checkboxInput("limits", "Set x-axis ranges"), 
            shiny::conditionalPanel(condition = "input.limits == true", 
                shiny::numericInput("lxlim", "x-axis lower", 
                  zapsmall(range[1], digits = 2)), shiny::numericInput("uxlim", 
                  "x-axis upper", zapsmall(range[2], digits = 2))))
        input_control <- shiny::tagList(input_control, setlim)
    }
    return(input_control)
}
get_input_data <-
function (spec_list, prefix_input_id = "var_", input) 
{
    response_var <- attr(spec_list, "response")
    model_class <- attr(spec_list, "model_class")
    all_vars <- if (any(model_class %in% "coxph")) 
        c(response_var[[1]], names(spec_list))
    else names(spec_list)
    data_classes <- attr(spec_list, "data_classes")[all_vars]
    new_row <- data.frame(lapply(all_vars, function(p) {
        val <- input[[paste0(prefix_input_id, p)]]
        if (!is.numeric(val) && (data_classes[[p]] == "numeric")) 
            val <- as.numeric(val)
        return(val)
    }), stringsAsFactors = FALSE, check.names = FALSE)
    colnames(new_row) <- all_vars
    return(new_row)
}
gen_pred_plotly <-
function (pred_data, limits, clevel, DNxlab, DNylab) 
{
    if (nrow(pred_data) == 0) {
        return(NULL)
    }
    ylimits <- c(0 - 0.5, 10 + 0.5)
    xlimits <- limits
    colour_vec <- c("#0E0000", "#0066CC", "#E41A1C", "#54A552", 
        "#FF8000", "#BA55D3", "#006400", "#994C00", "#F781BF", 
        "#00BFFF", "#A9A9A9")
    pred_data$whole_row_tooltip <- apply(pred_data, 1, function(row) {
        paste0("<b>", names(row), ":</b> ", row, collapse = "<br>")
    })
    pred_data$row_index <- seq_len(nrow(pred_data))
    pred_data$col_vec <- rep_len(colour_vec, length.out = nrow(pred_data))
    plot_dat <- pred_data
    if (nrow(pred_data) > 11) {
        plot_dat <- pred_data[-c(1:(nrow(pred_data) - 11)), ]
        ylimits <- c(nrow(pred_data) - 11.5, nrow(pred_data) - 
            0.5)
    }
    row_index <- plot_dat$row_index
    Prediction <- plot_dat$Prediction
    whole_row_tooltip <- plot_dat$whole_row_tooltip
    Upper.bound <- plot_dat$Upper.bound
    Lower.bound <- plot_dat$Lower.bound
    col_vec <- plot_dat$col_vec
    p <- ggplot2::ggplot(, aes(y = I(row_index - 1), x = Prediction, 
        text = whole_row_tooltip)) + ggplot2::geom_errorbar(aes(xmax = Upper.bound, 
        xmin = Lower.bound), linewidth = 1.45, width = 0.40000000000000002, 
        colour = col_vec) + ggplot2::geom_point(size = 2, color = col_vec, 
        shape = 15) + ggplot2::ylim(ylimits[1], ylimits[2]) + 
        ggplot2::coord_cartesian(xlim = xlimits) + ggplot2::labs(title = paste(clevel * 
        100, "% ", "Confidence Interval", sep = ""), x = DNxlab, 
        y = DNylab) + ggplot2::theme_bw() + ggplot2::theme(axis.text.y = element_blank(), 
        text = element_text(face = "bold", size = 10))
    gp <- plotly::ggplotly(p, tooltip = c("text"))
    gp$elementId <- NULL
    return(gp)
}
gen_pred_KMplot <-
function (pred_surv_data, ptype, alpha, KMtitle, KMxlab, KMylab) 
{
    if (is.null(pred_surv_data)) {
        return(NULL)
    }
    combined_df <- pred_surv_data
    colour_vec <- c("#0E0000", "#0066CC", "#E41A1C", "#54A552", 
        "#FF8000", "#BA55D3", "#006400", "#994C00", "#F781BF", 
        "#00BFFF", "#A9A9A9")
    time <- combined_df$time
    surv <- combined_df$surv
    event <- combined_df$event
    n.risk <- combined_df$n.risk
    index <- combined_df$index
    if (alpha) {
        if (ptype == "st") {
            pl <- ggplot2::ggplot() + ggplot2::geom_step(aes(x = time, 
                y = surv, alpha = n.risk, group = index), colour = colour_vec[index])
        }
        else {
            pl <- ggplot2::ggplot() + ggplot2::geom_step(aes(x = time, 
                y = event, alpha = n.risk, group = index), colour = colour_vec[index])
        }
    }
    else {
        if (ptype == "st") {
            pl <- ggplot2::ggplot() + ggplot2::geom_step(aes(x = time, 
                y = surv, group = index), colour = colour_vec[index])
        }
        else {
            pl <- ggplot2::ggplot() + ggplot2::geom_step(aes(x = time, 
                y = event, group = index), colour = colour_vec[index])
        }
    }
    pl <- pl + ggplot2::ylim(0, 1) + ggplot2::xlim(0, max(time) * 
        1.05) + ggplot2::labs(title = KMtitle, x = KMxlab, y = KMylab) + 
        ggplot2::theme_bw() + ggplot2::theme(text = element_text(face = "bold", 
        size = 12), legend.position = "none", plot.title = element_text(hjust = 0.5))
    print(pl)
}
get_xlab_response <-
function (model) 
{
    Terms <- terms(formula(getCall(model)))
    response_name <- attr(Terms, "variables")[[2]]
    if (is.symbol(response_name)) {
        return(deparse(response_name))
    }
    if (is.call(response_name)) {
        if (identical(response_name[[1]], str2lang("Surv"))) {
            return(deparse(response_name[[2]]))
        }
        else {
            return(deparse(response_name))
        }
    }
    return("Response")
}
extract_name <-
function (expr) 
{
    if (is.symbol(expr)) {
        return(expr)
    }
    if (is.character(expr)) {
        return(as.symbol(expr))
    }
    if (is.call(expr)) {
        if (identical(expr[[1]], quote(get))) {
            return(as.symbol(eval(expr[[2]])))
        }
        if (identical(expr[[1]], quote(mget))) {
            return(as.symbol(eval(expr[[2]])))
        }
        if (identical(expr[[1]], quote(`$`))) {
            return(as.symbol(expr[[3]]))
        }
        if (identical(expr[[1]], quote(`[[`))) {
            if (is.character(expr[[3]])) {
                return(as.symbol(as.symbol(expr[[3]])))
            }
            if (is.symbol(expr[[3]]) || is.call(expr[[3]])) {
                return(as.symbol(eval(expr[[3]])))
            }
        }
        return(sapply(all.vars(expr), as.symbol, USE.NAMES = FALSE))
    }
    NULL
}
get_data <-
function (model, data = NULL) 
{
    UseMethod("get_data")
}
get_data.default <-
function (model, data = NULL) 
{
    call_list <- as.list(stats::getCall(model))
    mterms <- try(model$terms %||% attr(model, "terms") %||% 
        terms(formula(model)), silent = TRUE)
    if (inherits(mterms, "try-error")) 
        stop("no terms component in the model")
    variables <- as.list(attr(mterms, "variables"))
    variables <- variables[-c(1)]
    if (attr(mterms, "response") == 1) {
        response <- extract_name(variables[[1]])
        regressor <- unique(sapply(variables[-1], extract_name))
    }
    else {
        response <- ""
        regressor <- unique(sapply(variables, extract_name))
    }
    offset <- extract_name(call_list$offset %||% NULL)
    all_vars <- unique(c(response, regressor, offset))
    df_call <- as.call(c(as.name("list"), all_vars))
    fenv <- environment(mterms) %||% parent.frame()
    data <- call_list$data %||% data %||% NULL
    data <- try(eval(data, fenv), silent = TRUE)
    if (inherits(data, "try-error")) 
        stop("Provide a dataset containing all the variables in the model.")
    raw_df <- try(as.data.frame(setNames(eval(df_call, data, 
        fenv), all_vars), check.names = FALSE), silent = TRUE)
    if (inherits(raw_df, "try-error")) 
        stop("Variables cannot be extracted. Rewrite the formula or provide the dataset.")
    valid_var_names <- try(get_pred(model, new_data = na.omit(raw_df)[1, 
        , drop = FALSE], clevel = 0.94999999999999996, ptype = "st"), 
        silent = TRUE)
    if (inherits(valid_var_names, "try-error")) 
        stop("Variables cannot be extracted. Rewrite the formula or provide the dataset.")
    if (length(model$xlevels) == 0) {
        xlevels <- NULL
    }
    else {
        xlevels_name <- sapply(names(model$xlevels), function(x) {
            extract_name(str2lang(x))
        }, USE.NAMES = FALSE)
        xlevels <- model$xlevels
        names(xlevels) <- xlevels_name
    }
    data_class <- sapply(raw_df, function(var) {
        var_calss <- base::class(var)[1]
        return(var_calss)
    })
    range <- get_range(model)
    class <- base::class(model)
    attr(raw_df, "response") <- as.character(response)
    attr(raw_df, "regressor") <- as.character(regressor)
    attr(raw_df, "offset") <- as.character(offset)
    attr(raw_df, "xlevels") <- xlevels
    attr(raw_df, "model_class") <- class
    attr(raw_df, "data_classes") <- data_class
    attr(raw_df, "range") <- range
    return(raw_df)
}
get_data.lmerMod <-
function (model, data = NULL) 
{
    model_class <- base::class(model)
    model_formula <- stats::formula(model)
    formula_expanded <- reformulas::expandDoubleVerts(model_formula)
    fix_f <- reformulas::nobars(formula_expanded)
    has_response <- base::attr(terms(fix_f), "response") == 1
    resp_v <- if (has_response) 
        base::all.vars(fix_f)[1]
    else character(0)
    fixed_v <- if (has_response) 
        base::all.vars(fix_f)[-1]
    else all.vars(fix_f)
    r_bars <- reformulas::findbars(formula_expanded)
    rand_eff_v <- character(0)
    group_v <- character(0)
    if (length(r_bars) > 0) {
        rand_eff_v <- unique(unlist(lapply(r_bars, function(x) all.vars(x[[2]]))))
        group_v <- unique(unlist(lapply(r_bars, function(x) all.vars(x[[3]]))))
    }
    exclusive_group_v <- setdiff(group_v, union(fixed_v, rand_eff_v))
    fixed_rand_v <- union(fixed_v, rand_eff_v)
    fixed_rand_group_v <- union(union(fixed_v, rand_eff_v), group_v)
    response <- resp_v
    regressor <- c(exclusive_group_v, fixed_rand_v)
    group <- exclusive_group_v
    all_vars <- unique(c(response, regressor))
    all_vars <- lapply(all_vars, str2lang)
    df_call <- as.call(c(as.name("list"), all_vars))
    fenv <- environment(stats::terms(model)) %||% parent.frame()
    if (is.null(data)) {
        data <- lme4::getData(model)
    }
    else {
        data <- try(eval(data, fenv), silent = TRUE)
        if (inherits(data, "try-error")) 
            stop("Provide a dataset containing all the variables in the model.")
    }
    raw_df <- try(as.data.frame(setNames(eval(df_call, data, 
        fenv), all_vars), check.names = FALSE), silent = TRUE)
    if (inherits(raw_df, "try-error")) 
        stop("Variables cannot be extracted. Rewrite the formula or provide the dataset.")
    valid_var_names <- try(get_pred(model, new_data = na.omit(raw_df)[1, 
        ], clevel = 0.94999999999999996, ptype = "st"), silent = TRUE)
    if (inherits(valid_var_names, "try-error")) 
        stop("Variables cannot be extracted. Rewrite the formula or provide the dataset.")
    model_xlevels <- stats::.getXlevels(terms(model), stats::model.frame(model))
    if (length(model_xlevels) == 0) {
        xlevels <- NULL
    }
    else {
        xlevels_name <- sapply(names(model_xlevels), function(x) {
            extract_name(str2lang(x))
        }, USE.NAMES = FALSE)
        xlevels <- model_xlevels
        names(xlevels) <- xlevels_name
    }
    data_class <- sapply(raw_df, function(var) {
        var_calss <- base::class(var)[1]
        return(var_calss)
    })
    range <- get_range(model)
    attr(raw_df, "response") <- as.character(response)
    attr(raw_df, "regressor") <- as.character(regressor)
    attr(raw_df, "group") <- as.character(group)
    attr(raw_df, "model_class") <- model_class
    attr(raw_df, "range") <- range
    attr(raw_df, "data_classes") <- data_class
    attr(raw_df, "xlevels") <- xlevels
    return(raw_df)
}
get_data.rms <-
function (model, data = NULL) 
{
    call_list <- as.list(stats::getCall(model))
    mformula <- formula(model)
    mterms <- try(model$terms %||% attr(model, "terms") %||% 
        terms(formula(model)), silent = TRUE)
    if (inherits(mterms, "try-error")) 
        stop("no terms component in the model")
    variables <- as.list(attr(mterms, "variables"))
    variables <- variables[-c(1)]
    if (attr(mterms, "response") == 1) {
        response <- extract_name(variables[[1]])
        regressor <- unique(sapply(variables[-1], extract_name))
    }
    else {
        response <- ""
        regressor <- unique(sapply(variables, extract_name))
    }
    offset <- extract_name(call_list$offset %||% NULL)
    all_vars <- unique(c(response, regressor, offset))
    df_call <- as.call(c(as.name("list"), all_vars))
    fenv <- environment(mterms) %||% parent.frame()
    data <- call_list$data %||% data %||% NULL
    data <- try(eval(data, fenv), silent = TRUE)
    if (inherits(data, "try-error")) 
        stop("Provide a dataset containing all the variables in the model.")
    raw_df <- try(as.data.frame(setNames(eval(df_call, data, 
        fenv), all_vars), check.names = FALSE), silent = TRUE)
    if (inherits(raw_df, "try-error")) 
        stop("Variables cannot be extracted. Rewrite the formula or provide the dataset.")
    valid_var_names <- try(get_pred(model, new_data = na.omit(raw_df)[1, 
        ], clevel = 0.94999999999999996, ptype = "st"), silent = TRUE)
    if (inherits(valid_var_names, "try-error")) 
        stop("Variables cannot be extracted. Rewrite the formula or provide the dataset.")
    mf <- tryCatch(model.frame(model), error = function(e) NULL)
    if (is.null(mf) || !is.data.frame(mf)) 
        mf <- tryCatch(rms::modelData(data = raw_df, formula = mformula), 
            error = function(e) NULL)
    if (is.null(mf) || !is.data.frame(mf)) 
        mf <- tryCatch(model.frame(mformula, data = raw_df), 
            error = function(e) NULL)
    model_xlevels <- stats::.getXlevels(mterms, mf)
    if (length(model_xlevels) == 0) {
        xlevels <- NULL
    }
    else {
        xlevels_name <- sapply(names(model_xlevels), function(x) {
            extract_name(str2lang(x))
        }, USE.NAMES = FALSE)
        xlevels <- model_xlevels
        names(xlevels) <- xlevels_name
    }
    data_class <- sapply(raw_df, function(var) {
        var_calss <- base::class(var)[1]
        return(var_calss)
    })
    range <- get_range(model)
    class <- base::class(model)
    attr(raw_df, "response") <- as.character(response)
    attr(raw_df, "regressor") <- as.character(regressor)
    attr(raw_df, "offset") <- as.character(offset)
    attr(raw_df, "xlevels") <- xlevels
    attr(raw_df, "model_class") <- class
    attr(raw_df, "data_classes") <- data_class
    attr(raw_df, "range") <- range
    return(raw_df)
}
get_pred <-
function (model, new_data, clevel, ...) 
{
    UseMethod("get_pred")
}
get_pred.coxph <-
function (model, new_data, clevel, ptype, ...) 
{
    mterms <- terms(model)
    mterms <- as.list(attr(mterms, "variables"))
    mterms <- mterms[-c(1)]
    response <- all.vars(attr(terms(model), "variables"))[[1]]
    sf <- survival::survfit(model, newdata = new_data, conf.int = clevel)
    max_time <- max(sf$time, na.rm = TRUE)
    if (new_data[[response]] <= max_time) {
        pred <- summary(sf, time = new_data[[response]])
    }
    else {
        pred <- summary(sf, time = max_time)
        new_data[[response]] <- max_time
    }
    if (ptype == "st") {
        fit <- pred$surv
        lower_bound <- pred$lower
        upper_bound <- pred$upper
    }
    else {
        fit <- 1 - pred$surv
        upper_bound <- 1 - pred$lower
        lower_bound <- 1 - pred$upper
    }
    Prediction <- zapsmall(fit, digits = 3)
    Lower.bound <- zapsmall(lower_bound, digits = 3)
    Upper.bound <- zapsmall(upper_bound, digits = 3)
    pred_df <- data.frame(new_data, Prediction = Prediction, 
        Lower.bound = Lower.bound, Upper.bound = Upper.bound, 
        check.names = FALSE)
    return(pred_df)
}
get_pred.cph <-
function (model, new_data, clevel, ptype, ...) 
{
    mterms <- terms(model)
    mterms <- as.list(attr(mterms, "variables"))
    response <- all.vars(mterms[[2]])[[1]]
    time_at <- new_data[[response]]
    survpred <- rms::survest(model, newdata = new_data, times = time_at, 
        conf.int = clevel)
    if (ptype == "st") {
        fit <- survpred$surv
        lower_bound <- survpred$lower
        upper_bound <- survpred$upper
    }
    else {
        fit <- 1 - survpred$surv
        upper_bound <- 1 - survpred$lower
        lower_bound <- 1 - survpred$upper
    }
    Prediction <- zapsmall(fit, digits = 3)
    Lower.bound <- zapsmall(lower_bound, digits = 3)
    Upper.bound <- zapsmall(upper_bound, digits = 3)
    pred_df <- data.frame(new_data, Prediction = Prediction, 
        Lower.bound = Lower.bound, Upper.bound = Upper.bound, 
        check.names = FALSE)
    return(pred_df)
}
get_pred.default <-
function (model, new_data, clevel, ...) 
{
    stop("No method for prediction for this model")
}
get_pred.gam <-
function (model, new_data, clevel, ...) 
{
    linkinv <- family(model)$linkinv
    pred <- mgcv::predict.gam(model, newdata = new_data, clevel = clevel, 
        se.fit = TRUE)
    fit <- pred$fit
    se.fit <- pred$se.fit
    lower_bound <- fit - (qnorm(1 - (1 - clevel)/2) * se.fit)
    upper_bound <- fit + (qnorm(1 - (1 - clevel)/2) * se.fit)
    fit <- linkinv(fit)
    lower_bound <- linkinv(lower_bound)
    upper_bound <- linkinv(upper_bound)
    Prediction <- zapsmall(fit, digits = 3)
    Lower.bound <- zapsmall(lower_bound, digits = 3)
    Upper.bound <- zapsmall(upper_bound, digits = 3)
    pred_df <- data.frame(new_data, Prediction = Prediction, 
        Lower.bound = Lower.bound, Upper.bound = Upper.bound, 
        check.names = FALSE)
    return(pred_df)
}
get_pred.glm <-
function (model, new_data, clevel, ...) 
{
    linkinv <- family(model)$linkinv
    pred <- predict(model, newdata = new_data, se.fit = TRUE)
    fit <- pred$fit
    se.fit <- pred$se.fit
    lower_bound <- fit - (qnorm(1 - (1 - clevel)/2) * se.fit)
    upper_bound <- fit + (qnorm(1 - (1 - clevel)/2) * se.fit)
    fit <- linkinv(fit)
    lower_bound <- linkinv(lower_bound)
    upper_bound <- linkinv(upper_bound)
    Prediction <- zapsmall(fit, digits = 3)
    Lower.bound <- zapsmall(lower_bound, digits = 3)
    Upper.bound <- zapsmall(upper_bound, digits = 3)
    pred_df <- data.frame(new_data, Prediction = Prediction, 
        Lower.bound = Lower.bound, Upper.bound = Upper.bound, 
        check.names = FALSE)
    return(pred_df)
}
get_pred.Glm <-
function (model, new_data, clevel, ...) 
{
    linkinv <- family(model)$linkinv
    pred <- predict(model, newdata = new_data, se.fit = TRUE, 
        type = "lp")
    fit <- pred$linear.predictors
    se.fit <- pred$se.fit
    lower_bound <- fit - (qnorm(1 - (1 - clevel)/2) * se.fit)
    upper_bound <- fit + (qnorm(1 - (1 - clevel)/2) * se.fit)
    fit <- linkinv(fit)
    lower_bound <- linkinv(lower_bound)
    upper_bound <- linkinv(upper_bound)
    Prediction <- zapsmall(fit, digits = 3)
    Lower.bound <- zapsmall(lower_bound, digits = 3)
    Upper.bound <- zapsmall(upper_bound, digits = 3)
    pred_df <- data.frame(new_data, Prediction = Prediction, 
        Lower.bound = Lower.bound, Upper.bound = Upper.bound, 
        check.names = FALSE)
    return(pred_df)
}
get_pred.lm <-
function (model, new_data, clevel, ...) 
{
    pred <- predict(model, newdata = new_data, se.fit = TRUE)
    fit <- pred$fit
    se.fit <- pred$se.fit
    lower_bound <- fit - (qnorm(1 - (1 - clevel)/2) * se.fit)
    upper_bound <- fit + (qnorm(1 - (1 - clevel)/2) * se.fit)
    Prediction <- zapsmall(fit, digits = 3)
    Lower.bound <- zapsmall(lower_bound, digits = 3)
    Upper.bound <- zapsmall(upper_bound, digits = 3)
    pred_df <- data.frame(new_data, Prediction = Prediction, 
        Lower.bound = Lower.bound, Upper.bound = Upper.bound, 
        check.names = FALSE)
    return(pred_df)
}
get_pred.lmerMod <-
function (model, new_data, clevel, ...) 
{
    pred <- as.data.frame(predict(model, newdata = new_data, 
        se.fit = TRUE, allow.new.levels = TRUE))
    fit <- pred$fit
    se.fit <- pred$se.fit
    lower_bound <- fit - (qnorm(1 - (1 - clevel)/2) * se.fit)
    upper_bound <- fit + (qnorm(1 - (1 - clevel)/2) * se.fit)
    Prediction <- zapsmall(fit, digits = 4)
    Lower.bound <- zapsmall(lower_bound, digits = 4)
    Upper.bound <- zapsmall(upper_bound, digits = 4)
    pred_df <- data.frame(new_data, Prediction = Prediction, 
        Lower.bound = Lower.bound, Upper.bound = Upper.bound, 
        check.names = FALSE)
    return(pred_df)
}
get_pred.lrm <-
function (model, new_data, clevel, ...) 
{
    pred <- predict(model, newdata = new_data, se.fit = TRUE, 
        type = "lp")
    fit <- pred$linear.predictors
    se.fit <- pred$se.fit
    lower_bound <- fit - (qnorm(1 - (1 - clevel)/2) * se.fit)
    upper_bound <- fit + (qnorm(1 - (1 - clevel)/2) * se.fit)
    fit <- plogis(fit)
    lower_bound <- plogis(lower_bound)
    upper_bound <- plogis(upper_bound)
    Prediction <- zapsmall(fit, digits = 3)
    Lower.bound <- zapsmall(lower_bound, digits = 3)
    Upper.bound <- zapsmall(upper_bound, digits = 3)
    pred_df <- data.frame(new_data, Prediction = Prediction, 
        Lower.bound = Lower.bound, Upper.bound = Upper.bound, 
        check.names = FALSE)
    return(pred_df)
}
get_pred.ols <-
function (model, new_data, clevel, ...) 
{
    pred <- predict(model, newdata = new_data, se.fit = TRUE, 
        type = "lp")
    fit <- pred$linear.predictors
    se.fit <- pred$se.fit
    lower_bound <- fit - (qnorm(1 - (1 - clevel)/2) * se.fit)
    upper_bound <- fit + (qnorm(1 - (1 - clevel)/2) * se.fit)
    Prediction <- zapsmall(fit, digits = 3)
    Lower.bound <- zapsmall(lower_bound, digits = 3)
    Upper.bound <- zapsmall(upper_bound, digits = 3)
    pred_df <- data.frame(new_data, Prediction = Prediction, 
        Lower.bound = Lower.bound, Upper.bound = Upper.bound, 
        check.names = FALSE)
    return(pred_df)
}
get_pred_surv_curv <-
function (model, new_data) 
{
    UseMethod("get_pred_surv_curv")
}
get_pred_surv_curv.coxph <-
function (model, new_data) 
{
    survfit_obj <- survival::survfit(model, newdata = new_data)
    data_out <- data.frame(time = survfit_obj[["time"]], n.risk = survfit_obj[["n.risk"]], 
        surv = survfit_obj[["surv"]], event = I(1 - survfit_obj[["surv"]]))
    return(data_out)
}
get_pred_surv_curv.cph <-
function (model, new_data) 
{
    survfit_obj <- rms::survest(model, newdata = new_data)
    data_out <- data.frame(time = survfit_obj[["time"]], n.risk = survfit_obj[["n.risk"]], 
        surv = survfit_obj[["surv"]], event = I(1 - survfit_obj[["surv"]]))
    return(data_out)
}
get_range <-
function (model) 
{
    UseMethod("get_range")
}
get_range.coxph <-
function (model) 
{
    return(c(0, 1))
}
get_range.cph <-
function (model) 
{
    return(c(0, 1))
}
get_range.default <-
function (model) 
{
    NULL
}
get_range.glm <-
function (model) 
{
    model_family <- family(model)$family
    var_values <- stats::model.response(stats::model.frame(model))
    if (model_family == "gaussian") {
        range <- get_range.lm(model)
    }
    else if ((model_family == "binomial") || (model_family == 
        "quasibinomial")) {
        range <- c(0, 1)
    }
    else {
        range <- c(round(min(var_values, na.rm = TRUE), 2), round(max(var_values, 
            na.rm = TRUE), 2))
    }
    return(range)
}
get_range.Glm <-
function (model) 
{
    range <- get_range.glm(model)
    return(range)
}
get_range.lm <-
function (model) 
{
    response <- stats::model.response(stats::model.frame(model))
    mean_resp <- mean(response, na.rm = TRUE)
    sd_resp <- sd(response, na.rm = TRUE)
    range <- mean_resp + c(-3, 3) * sd_resp
    return(round(range, 2))
}
get_range.lmerMod <-
function (model) 
{
    get_range.lm(model)
}
get_range.lrm <-
function (model) 
{
    return(c(0, 1))
}
get_range.ols <-
function (model) 
{
    range <- get_range.lm(model)
    return(range)
}
get_summary <-
function (model, m.summary = c("raw", "formatted")) 
{
    UseMethod("get_summary")
}
get_summary.default <-
function (model, m.summary = c("raw", "formatted")) 
{
    m.summary <- match.arg(m.summary)
    if (m.summary == "raw") {
        return(summary(model))
    }
    else {
        return(broom::tidy(model))
    }
}
get_summary.lmerMod <-
function (model, m.summary = c("raw", "formatted")) 
{
    m.summary <- match.arg(m.summary)
    if (m.summary == "raw") {
        return(summary(model))
    }
    else {
        return(broom.mixed::tidy(model))
    }
}
get_summary.rms <-
function (model, m.summary = c("raw", "formatted")) 
{
    m.summary <- match.arg(m.summary)
    if (m.summary == "raw") {
        return(model)
    }
    else {
        return(model)
    }
}
resolve_DNlimits <-
function (DNlimits) 
{
    return(DNlimits)
}
resolve_DNtitle <-
function (DNtitle) 
{
    if (is.null(DNtitle)) {
        DNtitle <- "Dynamic Nomogram"
    }
    return(DNtitle)
}
resolve_DNxlab <-
function (DNxlab, model, ptype) 
{
    response_name <- get_xlab_response(model)
    if (is.null(DNxlab)) {
        if (inherits(model, "lrm")) {
            DNxlab <- "Probability"
        }
        else if (inherits(model, "glm") && any(model$family$family %in% 
            c("binomial", "quasibinomial"))) {
            DNxlab <- "Probability"
        }
        else if (inherits(model, c("coxph", "cph"))) {
            if (ptype == "st") {
                DNxlab <- "Survival probability"
            }
            else {
                DNxlab <- "Probability"
            }
        }
        else {
            DNxlab <- response_name
        }
    }
    return(DNxlab)
}
resolve_DNylab <-
function (DNylab) 
{
    return(DNylab)
}
resolve_KMtitle <-
function (KMtitle, ptype) 
{
    if (is.null(KMtitle)) {
        if (ptype == "st") {
            KMtitle <- "Estimated Survival Probability"
        }
        else {
            KMtitle <- "Estimated Probability"
        }
    }
    return(KMtitle)
}
resolve_KMxlab <-
function (KMxlab) 
{
    if (is.null(KMxlab)) {
        KMxlab <- "Follow Up Time"
    }
    return(KMxlab)
}
resolve_KMylab <-
function (KMylab, ptype) 
{
    if (is.null(KMylab)) {
        if (ptype == "st") {
            KMylab <- "S(t)"
        }
        else {
            KMylab <- "F(t)"
        }
    }
    return(KMylab)
}
get_var_spec <-
function (data) 
{
    stopifnot(is.data.frame(data))
    response <- attr(data, "response")
    regressor <- attr(data, "regressor")
    group <- attr(data, "group")
    offset <- attr(data, "offset")
    xlevels <- attr(data, "xlevels")
    xlevels_name <- names(xlevels)
    model_class <- attr(data, "model_class")
    family <- attr(data, "family")
    covariates <- c(regressor, offset)
    data_class <- attr(data, "data_classes")
    range <- attr(data, "range")
    if (is.null(covariates)) 
        covariates <- names(data)
    specs <- lapply(covariates, function(x) {
        if (is.numeric(data[[x]]) && (x %in% group)) {
            choices <- unique(stats::na.omit(data[[x]]))
            return(list(type = "categorical", choices = choices, 
                default = choices[1]))
        }
        if (x %in% xlevels_name) {
            choices <- unique(stats::na.omit(data[[x]]))
            names(choices) <- xlevels[[x]]
            return(list(type = "categorical", choices = choices, 
                default = choices[1]))
        }
        if (is.numeric(data[[x]]) && !(x %in% xlevels_name)) {
            return(list(type = "numeric", min = round(min(data[[x]], 
                na.rm = TRUE), 2), max = round(max(data[[x]], 
                na.rm = TRUE), 2), default = round(stats::median(data[[x]], 
                na.rm = TRUE), 2)))
        }
        if (is.factor(data[[x]]) && !(x %in% xlevels_name)) {
            return(list(type = "categorical", choices = levels(data[[x]]), 
                default = levels(data[[x]])[1]))
        }
        if (is.character(data[[x]]) && !(x %in% xlevels_name)) {
            choices <- unique(stats::na.omit(data[[x]]))
            return(list(type = "categorical", choices = choices, 
                default = choices[1]))
        }
        if (is.logical(data[[x]])) {
            return(list(type = "categorical", choices = c(TRUE, 
                FALSE), default = TRUE))
        }
        list(type = class(data[[x]])[1])
    })
    names(specs) <- covariates
    specs <- mapply(function(x, y) {
        return(c(name = x, y))
    }, names(specs), specs, SIMPLIFY = FALSE)
    if (any(model_class %in% c("coxph"))) {
        surv_var <- data[[response[[1]]]]
        survival_time_range <- c(min(surv_var, na.rm = TRUE), 
            max(surv_var, na.rm = TRUE))
        survival_time_median <- mean(surv_var, na.rm = TRUE)
        survival_time <- list(survival_time_range = survival_time_range, 
            survival_time_median = survival_time_median)
        attr(specs, "survival_time") <- survival_time
    }
    attr(specs, "response") <- response
    attr(specs, "regressor") <- regressor
    attr(specs, "group") <- group
    attr(specs, "offset") <- offset
    attr(specs, "range") <- range
    attr(specs, "model_class") <- model_class
    attr(specs, "data_classes") <- data_class
    return(specs)
}
make_input_panel <-
function (spec_list, DNlimits, covariate = c("slider", "numeric"), 
    prefix_input_id = "var_") 
{
    stopifnot(is.list(spec_list))
    covariate <- match.arg(covariate)
    model_class <- attr(spec_list, "model_class")
    response_var <- attr(spec_list, "response")
    range <- attr(spec_list, "range")
    group <- attr(spec_list, "group")
    input_control <- lapply(spec_list, function(lt) {
        if (lt$type == "numeric" && covariate == "numeric") {
            return(shiny::numericInput(inputId = paste0(prefix_input_id, 
                lt$name), label = paste(lt$name), value = as.numeric(lt$default), 
                min = as.numeric(lt$min), max = as.numeric(lt$max)))
        }
        if (lt$type == "numeric" && covariate == "slider") {
            return(shiny::sliderInput(inputId = paste0(prefix_input_id, 
                lt$name), label = paste(lt$name), value = as.numeric(lt$default), 
                min = as.numeric(lt$min), max = as.numeric(lt$max)))
        }
        if (lt$type == "categorical" && !(lt$name %in% group)) {
            return(shiny::selectInput(inputId = paste0(prefix_input_id, 
                lt$name), label = paste(lt$name), choices = lt$choices, 
                selected = as.character(lt$default)))
        }
        if (lt$type == "categorical" && (lt$name %in% group)) {
            gr_choices <- c(NA, lt$choices)
            names(gr_choices) <- c("New level", lt$choices)
            return(shiny::selectInput(inputId = paste0(prefix_input_id, 
                lt$name), label = paste(lt$name), choices = gr_choices, 
                selected = gr_choices[1]))
        }
    })
    if (any(model_class %in% c("coxph"))) {
        survival_time_range <- attr(spec_list, "survival_time")$survival_time_range
        survival_time_median <- attr(spec_list, "survival_time")$survival_time_median
        if (covariate == "slider") {
            surv_ui <- list(br(), shiny::checkboxInput("times", 
                "Predicted Survival at this Follow Up:"), shiny::conditionalPanel(condition = "input.times == true", 
                shiny::sliderInput(paste0(prefix_input_id, response_var[1]), 
                  paste(response_var[1]), min = 0, max = survival_time_range[2], 
                  value = survival_time_median)), shiny::checkboxInput("alpha", 
                "Alpha blending (transparency)", value = TRUE))
        }
        else {
            surv_ui <- list(br(), shiny::checkboxInput("times", 
                "Predicted Survival at this Follow Up:"), shiny::conditionalPanel(condition = "input.times == true", 
                shiny::numericInput(paste0(prefix_input_id, response_var[1]), 
                  paste(response_var[1]), min = 0, max = survival_time_range[2], 
                  value = survival_time_median)), shiny::checkboxInput("alpha", 
                "Alpha blending (transparency)", value = TRUE))
        }
        input_control <- shiny::tagList(input_control, surv_ui)
    }
    if (is.null(DNlimits) && !any(model_class %in% c("coxph", 
        "cph"))) {
        setlim <- list(shiny::checkboxInput("limits", "Set x-axis ranges"), 
            shiny::conditionalPanel(condition = "input.limits == true", 
                shiny::numericInput("lxlim", "x-axis lower", 
                  zapsmall(range[1], digits = 2)), shiny::numericInput("uxlim", 
                  "x-axis upper", zapsmall(range[2], digits = 2))))
        input_control <- shiny::tagList(input_control, setlim)
    }
    return(input_control)
}
get_input_data <-
function (spec_list, prefix_input_id = "var_", input) 
{
    response_var <- attr(spec_list, "response")
    model_class <- attr(spec_list, "model_class")
    all_vars <- if (any(model_class %in% "coxph")) 
        c(response_var[[1]], names(spec_list))
    else names(spec_list)
    data_classes <- attr(spec_list, "data_classes")[all_vars]
    new_row <- data.frame(lapply(all_vars, function(p) {
        val <- input[[paste0(prefix_input_id, p)]]
        if (!is.numeric(val) && (data_classes[[p]] == "numeric")) 
            val <- as.numeric(val)
        return(val)
    }), stringsAsFactors = FALSE, check.names = FALSE)
    colnames(new_row) <- all_vars
    return(new_row)
}
gen_pred_plotly <-
function (pred_data, limits, clevel, DNxlab, DNylab) 
{
    if (nrow(pred_data) == 0) {
        return(NULL)
    }
    ylimits <- c(0 - 0.5, 10 + 0.5)
    xlimits <- limits
    colour_vec <- c("#0E0000", "#0066CC", "#E41A1C", "#54A552", 
        "#FF8000", "#BA55D3", "#006400", "#994C00", "#F781BF", 
        "#00BFFF", "#A9A9A9")
    pred_data$whole_row_tooltip <- apply(pred_data, 1, function(row) {
        paste0("<b>", names(row), ":</b> ", row, collapse = "<br>")
    })
    pred_data$row_index <- seq_len(nrow(pred_data))
    pred_data$col_vec <- rep_len(colour_vec, length.out = nrow(pred_data))
    plot_dat <- pred_data
    if (nrow(pred_data) > 11) {
        plot_dat <- pred_data[-c(1:(nrow(pred_data) - 11)), ]
        ylimits <- c(nrow(pred_data) - 11.5, nrow(pred_data) - 
            0.5)
    }
    row_index <- plot_dat$row_index
    Prediction <- plot_dat$Prediction
    whole_row_tooltip <- plot_dat$whole_row_tooltip
    Upper.bound <- plot_dat$Upper.bound
    Lower.bound <- plot_dat$Lower.bound
    col_vec <- plot_dat$col_vec
    p <- ggplot2::ggplot(, aes(y = I(row_index - 1), x = Prediction, 
        text = whole_row_tooltip)) + ggplot2::geom_errorbar(aes(xmax = Upper.bound, 
        xmin = Lower.bound), linewidth = 1.45, width = 0.40000000000000002, 
        colour = col_vec) + ggplot2::geom_point(size = 2, color = col_vec, 
        shape = 15) + ggplot2::ylim(ylimits[1], ylimits[2]) + 
        ggplot2::coord_cartesian(xlim = xlimits) + ggplot2::labs(title = paste(clevel * 
        100, "% ", "Confidence Interval", sep = ""), x = DNxlab, 
        y = DNylab) + ggplot2::theme_bw() + ggplot2::theme(axis.text.y = element_blank(), 
        text = element_text(face = "bold", size = 10))
    gp <- plotly::ggplotly(p, tooltip = c("text"))
    gp$elementId <- NULL
    return(gp)
}
gen_pred_KMplot <-
function (pred_surv_data, ptype, alpha, KMtitle, KMxlab, KMylab) 
{
    if (is.null(pred_surv_data)) {
        return(NULL)
    }
    combined_df <- pred_surv_data
    colour_vec <- c("#0E0000", "#0066CC", "#E41A1C", "#54A552", 
        "#FF8000", "#BA55D3", "#006400", "#994C00", "#F781BF", 
        "#00BFFF", "#A9A9A9")
    time <- combined_df$time
    surv <- combined_df$surv
    event <- combined_df$event
    n.risk <- combined_df$n.risk
    index <- combined_df$index
    if (alpha) {
        if (ptype == "st") {
            pl <- ggplot2::ggplot() + ggplot2::geom_step(aes(x = time, 
                y = surv, alpha = n.risk, group = index), colour = colour_vec[index])
        }
        else {
            pl <- ggplot2::ggplot() + ggplot2::geom_step(aes(x = time, 
                y = event, alpha = n.risk, group = index), colour = colour_vec[index])
        }
    }
    else {
        if (ptype == "st") {
            pl <- ggplot2::ggplot() + ggplot2::geom_step(aes(x = time, 
                y = surv, group = index), colour = colour_vec[index])
        }
        else {
            pl <- ggplot2::ggplot() + ggplot2::geom_step(aes(x = time, 
                y = event, group = index), colour = colour_vec[index])
        }
    }
    pl <- pl + ggplot2::ylim(0, 1) + ggplot2::xlim(0, max(time) * 
        1.05) + ggplot2::labs(title = KMtitle, x = KMxlab, y = KMylab) + 
        ggplot2::theme_bw() + ggplot2::theme(text = element_text(face = "bold", 
        size = 12), legend.position = "none", plot.title = element_text(hjust = 0.5))
    print(pl)
}
get_xlab_response <-
function (model) 
{
    Terms <- terms(formula(getCall(model)))
    response_name <- attr(Terms, "variables")[[2]]
    if (is.symbol(response_name)) {
        return(deparse(response_name))
    }
    if (is.call(response_name)) {
        if (identical(response_name[[1]], str2lang("Surv"))) {
            return(deparse(response_name[[2]]))
        }
        else {
            return(deparse(response_name))
        }
    }
    return("Response")
}
extract_name <-
function (expr) 
{
    if (is.symbol(expr)) {
        return(expr)
    }
    if (is.character(expr)) {
        return(as.symbol(expr))
    }
    if (is.call(expr)) {
        if (identical(expr[[1]], quote(get))) {
            return(as.symbol(eval(expr[[2]])))
        }
        if (identical(expr[[1]], quote(mget))) {
            return(as.symbol(eval(expr[[2]])))
        }
        if (identical(expr[[1]], quote(`$`))) {
            return(as.symbol(expr[[3]]))
        }
        if (identical(expr[[1]], quote(`[[`))) {
            if (is.character(expr[[3]])) {
                return(as.symbol(as.symbol(expr[[3]])))
            }
            if (is.symbol(expr[[3]]) || is.call(expr[[3]])) {
                return(as.symbol(eval(expr[[3]])))
            }
        }
        return(sapply(all.vars(expr), as.symbol, USE.NAMES = FALSE))
    }
    NULL
}
get_data <-
function (model, data = NULL) 
{
    UseMethod("get_data")
}
get_data.default <-
function (model, data = NULL) 
{
    call_list <- as.list(stats::getCall(model))
    mterms <- try(model$terms %||% attr(model, "terms") %||% 
        terms(formula(model)), silent = TRUE)
    if (inherits(mterms, "try-error")) 
        stop("no terms component in the model")
    variables <- as.list(attr(mterms, "variables"))
    variables <- variables[-c(1)]
    if (attr(mterms, "response") == 1) {
        response <- extract_name(variables[[1]])
        regressor <- unique(sapply(variables[-1], extract_name))
    }
    else {
        response <- ""
        regressor <- unique(sapply(variables, extract_name))
    }
    offset <- extract_name(call_list$offset %||% NULL)
    all_vars <- unique(c(response, regressor, offset))
    df_call <- as.call(c(as.name("list"), all_vars))
    fenv <- environment(mterms) %||% parent.frame()
    data <- call_list$data %||% data %||% NULL
    data <- try(eval(data, fenv), silent = TRUE)
    if (inherits(data, "try-error")) 
        stop("Provide a dataset containing all the variables in the model.")
    raw_df <- try(as.data.frame(setNames(eval(df_call, data, 
        fenv), all_vars), check.names = FALSE), silent = TRUE)
    if (inherits(raw_df, "try-error")) 
        stop("Variables cannot be extracted. Rewrite the formula or provide the dataset.")
    valid_var_names <- try(get_pred(model, new_data = na.omit(raw_df)[1, 
        , drop = FALSE], clevel = 0.94999999999999996, ptype = "st"), 
        silent = TRUE)
    if (inherits(valid_var_names, "try-error")) 
        stop("Variables cannot be extracted. Rewrite the formula or provide the dataset.")
    if (length(model$xlevels) == 0) {
        xlevels <- NULL
    }
    else {
        xlevels_name <- sapply(names(model$xlevels), function(x) {
            extract_name(str2lang(x))
        }, USE.NAMES = FALSE)
        xlevels <- model$xlevels
        names(xlevels) <- xlevels_name
    }
    data_class <- sapply(raw_df, function(var) {
        var_calss <- base::class(var)[1]
        return(var_calss)
    })
    range <- get_range(model)
    class <- base::class(model)
    attr(raw_df, "response") <- as.character(response)
    attr(raw_df, "regressor") <- as.character(regressor)
    attr(raw_df, "offset") <- as.character(offset)
    attr(raw_df, "xlevels") <- xlevels
    attr(raw_df, "model_class") <- class
    attr(raw_df, "data_classes") <- data_class
    attr(raw_df, "range") <- range
    return(raw_df)
}
get_data.lmerMod <-
function (model, data = NULL) 
{
    model_class <- base::class(model)
    model_formula <- stats::formula(model)
    formula_expanded <- reformulas::expandDoubleVerts(model_formula)
    fix_f <- reformulas::nobars(formula_expanded)
    has_response <- base::attr(terms(fix_f), "response") == 1
    resp_v <- if (has_response) 
        base::all.vars(fix_f)[1]
    else character(0)
    fixed_v <- if (has_response) 
        base::all.vars(fix_f)[-1]
    else all.vars(fix_f)
    r_bars <- reformulas::findbars(formula_expanded)
    rand_eff_v <- character(0)
    group_v <- character(0)
    if (length(r_bars) > 0) {
        rand_eff_v <- unique(unlist(lapply(r_bars, function(x) all.vars(x[[2]]))))
        group_v <- unique(unlist(lapply(r_bars, function(x) all.vars(x[[3]]))))
    }
    exclusive_group_v <- setdiff(group_v, union(fixed_v, rand_eff_v))
    fixed_rand_v <- union(fixed_v, rand_eff_v)
    fixed_rand_group_v <- union(union(fixed_v, rand_eff_v), group_v)
    response <- resp_v
    regressor <- c(exclusive_group_v, fixed_rand_v)
    group <- exclusive_group_v
    all_vars <- unique(c(response, regressor))
    all_vars <- lapply(all_vars, str2lang)
    df_call <- as.call(c(as.name("list"), all_vars))
    fenv <- environment(stats::terms(model)) %||% parent.frame()
    if (is.null(data)) {
        data <- lme4::getData(model)
    }
    else {
        data <- try(eval(data, fenv), silent = TRUE)
        if (inherits(data, "try-error")) 
            stop("Provide a dataset containing all the variables in the model.")
    }
    raw_df <- try(as.data.frame(setNames(eval(df_call, data, 
        fenv), all_vars), check.names = FALSE), silent = TRUE)
    if (inherits(raw_df, "try-error")) 
        stop("Variables cannot be extracted. Rewrite the formula or provide the dataset.")
    valid_var_names <- try(get_pred(model, new_data = na.omit(raw_df)[1, 
        ], clevel = 0.94999999999999996, ptype = "st"), silent = TRUE)
    if (inherits(valid_var_names, "try-error")) 
        stop("Variables cannot be extracted. Rewrite the formula or provide the dataset.")
    model_xlevels <- stats::.getXlevels(terms(model), stats::model.frame(model))
    if (length(model_xlevels) == 0) {
        xlevels <- NULL
    }
    else {
        xlevels_name <- sapply(names(model_xlevels), function(x) {
            extract_name(str2lang(x))
        }, USE.NAMES = FALSE)
        xlevels <- model_xlevels
        names(xlevels) <- xlevels_name
    }
    data_class <- sapply(raw_df, function(var) {
        var_calss <- base::class(var)[1]
        return(var_calss)
    })
    range <- get_range(model)
    attr(raw_df, "response") <- as.character(response)
    attr(raw_df, "regressor") <- as.character(regressor)
    attr(raw_df, "group") <- as.character(group)
    attr(raw_df, "model_class") <- model_class
    attr(raw_df, "range") <- range
    attr(raw_df, "data_classes") <- data_class
    attr(raw_df, "xlevels") <- xlevels
    return(raw_df)
}
get_data.rms <-
function (model, data = NULL) 
{
    call_list <- as.list(stats::getCall(model))
    mformula <- formula(model)
    mterms <- try(model$terms %||% attr(model, "terms") %||% 
        terms(formula(model)), silent = TRUE)
    if (inherits(mterms, "try-error")) 
        stop("no terms component in the model")
    variables <- as.list(attr(mterms, "variables"))
    variables <- variables[-c(1)]
    if (attr(mterms, "response") == 1) {
        response <- extract_name(variables[[1]])
        regressor <- unique(sapply(variables[-1], extract_name))
    }
    else {
        response <- ""
        regressor <- unique(sapply(variables, extract_name))
    }
    offset <- extract_name(call_list$offset %||% NULL)
    all_vars <- unique(c(response, regressor, offset))
    df_call <- as.call(c(as.name("list"), all_vars))
    fenv <- environment(mterms) %||% parent.frame()
    data <- call_list$data %||% data %||% NULL
    data <- try(eval(data, fenv), silent = TRUE)
    if (inherits(data, "try-error")) 
        stop("Provide a dataset containing all the variables in the model.")
    raw_df <- try(as.data.frame(setNames(eval(df_call, data, 
        fenv), all_vars), check.names = FALSE), silent = TRUE)
    if (inherits(raw_df, "try-error")) 
        stop("Variables cannot be extracted. Rewrite the formula or provide the dataset.")
    valid_var_names <- try(get_pred(model, new_data = na.omit(raw_df)[1, 
        ], clevel = 0.94999999999999996, ptype = "st"), silent = TRUE)
    if (inherits(valid_var_names, "try-error")) 
        stop("Variables cannot be extracted. Rewrite the formula or provide the dataset.")
    mf <- tryCatch(model.frame(model), error = function(e) NULL)
    if (is.null(mf) || !is.data.frame(mf)) 
        mf <- tryCatch(rms::modelData(data = raw_df, formula = mformula), 
            error = function(e) NULL)
    if (is.null(mf) || !is.data.frame(mf)) 
        mf <- tryCatch(model.frame(mformula, data = raw_df), 
            error = function(e) NULL)
    model_xlevels <- stats::.getXlevels(mterms, mf)
    if (length(model_xlevels) == 0) {
        xlevels <- NULL
    }
    else {
        xlevels_name <- sapply(names(model_xlevels), function(x) {
            extract_name(str2lang(x))
        }, USE.NAMES = FALSE)
        xlevels <- model_xlevels
        names(xlevels) <- xlevels_name
    }
    data_class <- sapply(raw_df, function(var) {
        var_calss <- base::class(var)[1]
        return(var_calss)
    })
    range <- get_range(model)
    class <- base::class(model)
    attr(raw_df, "response") <- as.character(response)
    attr(raw_df, "regressor") <- as.character(regressor)
    attr(raw_df, "offset") <- as.character(offset)
    attr(raw_df, "xlevels") <- xlevels
    attr(raw_df, "model_class") <- class
    attr(raw_df, "data_classes") <- data_class
    attr(raw_df, "range") <- range
    return(raw_df)
}
get_pred <-
function (model, new_data, clevel, ...) 
{
    UseMethod("get_pred")
}
get_pred.coxph <-
function (model, new_data, clevel, ptype, ...) 
{
    mterms <- terms(model)
    mterms <- as.list(attr(mterms, "variables"))
    mterms <- mterms[-c(1)]
    response <- all.vars(attr(terms(model), "variables"))[[1]]
    sf <- survival::survfit(model, newdata = new_data, conf.int = clevel)
    max_time <- max(sf$time, na.rm = TRUE)
    if (new_data[[response]] <= max_time) {
        pred <- summary(sf, time = new_data[[response]])
    }
    else {
        pred <- summary(sf, time = max_time)
        new_data[[response]] <- max_time
    }
    if (ptype == "st") {
        fit <- pred$surv
        lower_bound <- pred$lower
        upper_bound <- pred$upper
    }
    else {
        fit <- 1 - pred$surv
        upper_bound <- 1 - pred$lower
        lower_bound <- 1 - pred$upper
    }
    Prediction <- zapsmall(fit, digits = 3)
    Lower.bound <- zapsmall(lower_bound, digits = 3)
    Upper.bound <- zapsmall(upper_bound, digits = 3)
    pred_df <- data.frame(new_data, Prediction = Prediction, 
        Lower.bound = Lower.bound, Upper.bound = Upper.bound, 
        check.names = FALSE)
    return(pred_df)
}
get_pred.cph <-
function (model, new_data, clevel, ptype, ...) 
{
    mterms <- terms(model)
    mterms <- as.list(attr(mterms, "variables"))
    response <- all.vars(mterms[[2]])[[1]]
    time_at <- new_data[[response]]
    survpred <- rms::survest(model, newdata = new_data, times = time_at, 
        conf.int = clevel)
    if (ptype == "st") {
        fit <- survpred$surv
        lower_bound <- survpred$lower
        upper_bound <- survpred$upper
    }
    else {
        fit <- 1 - survpred$surv
        upper_bound <- 1 - survpred$lower
        lower_bound <- 1 - survpred$upper
    }
    Prediction <- zapsmall(fit, digits = 3)
    Lower.bound <- zapsmall(lower_bound, digits = 3)
    Upper.bound <- zapsmall(upper_bound, digits = 3)
    pred_df <- data.frame(new_data, Prediction = Prediction, 
        Lower.bound = Lower.bound, Upper.bound = Upper.bound, 
        check.names = FALSE)
    return(pred_df)
}
get_pred.default <-
function (model, new_data, clevel, ...) 
{
    stop("No method for prediction for this model")
}
get_pred.gam <-
function (model, new_data, clevel, ...) 
{
    linkinv <- family(model)$linkinv
    pred <- mgcv::predict.gam(model, newdata = new_data, clevel = clevel, 
        se.fit = TRUE)
    fit <- pred$fit
    se.fit <- pred$se.fit
    lower_bound <- fit - (qnorm(1 - (1 - clevel)/2) * se.fit)
    upper_bound <- fit + (qnorm(1 - (1 - clevel)/2) * se.fit)
    fit <- linkinv(fit)
    lower_bound <- linkinv(lower_bound)
    upper_bound <- linkinv(upper_bound)
    Prediction <- zapsmall(fit, digits = 3)
    Lower.bound <- zapsmall(lower_bound, digits = 3)
    Upper.bound <- zapsmall(upper_bound, digits = 3)
    pred_df <- data.frame(new_data, Prediction = Prediction, 
        Lower.bound = Lower.bound, Upper.bound = Upper.bound, 
        check.names = FALSE)
    return(pred_df)
}
get_pred.glm <-
function (model, new_data, clevel, ...) 
{
    linkinv <- family(model)$linkinv
    pred <- predict(model, newdata = new_data, se.fit = TRUE)
    fit <- pred$fit
    se.fit <- pred$se.fit
    lower_bound <- fit - (qnorm(1 - (1 - clevel)/2) * se.fit)
    upper_bound <- fit + (qnorm(1 - (1 - clevel)/2) * se.fit)
    fit <- linkinv(fit)
    lower_bound <- linkinv(lower_bound)
    upper_bound <- linkinv(upper_bound)
    Prediction <- zapsmall(fit, digits = 3)
    Lower.bound <- zapsmall(lower_bound, digits = 3)
    Upper.bound <- zapsmall(upper_bound, digits = 3)
    pred_df <- data.frame(new_data, Prediction = Prediction, 
        Lower.bound = Lower.bound, Upper.bound = Upper.bound, 
        check.names = FALSE)
    return(pred_df)
}
get_pred.Glm <-
function (model, new_data, clevel, ...) 
{
    linkinv <- family(model)$linkinv
    pred <- predict(model, newdata = new_data, se.fit = TRUE, 
        type = "lp")
    fit <- pred$linear.predictors
    se.fit <- pred$se.fit
    lower_bound <- fit - (qnorm(1 - (1 - clevel)/2) * se.fit)
    upper_bound <- fit + (qnorm(1 - (1 - clevel)/2) * se.fit)
    fit <- linkinv(fit)
    lower_bound <- linkinv(lower_bound)
    upper_bound <- linkinv(upper_bound)
    Prediction <- zapsmall(fit, digits = 3)
    Lower.bound <- zapsmall(lower_bound, digits = 3)
    Upper.bound <- zapsmall(upper_bound, digits = 3)
    pred_df <- data.frame(new_data, Prediction = Prediction, 
        Lower.bound = Lower.bound, Upper.bound = Upper.bound, 
        check.names = FALSE)
    return(pred_df)
}
get_pred.lm <-
function (model, new_data, clevel, ...) 
{
    pred <- predict(model, newdata = new_data, se.fit = TRUE)
    fit <- pred$fit
    se.fit <- pred$se.fit
    lower_bound <- fit - (qnorm(1 - (1 - clevel)/2) * se.fit)
    upper_bound <- fit + (qnorm(1 - (1 - clevel)/2) * se.fit)
    Prediction <- zapsmall(fit, digits = 3)
    Lower.bound <- zapsmall(lower_bound, digits = 3)
    Upper.bound <- zapsmall(upper_bound, digits = 3)
    pred_df <- data.frame(new_data, Prediction = Prediction, 
        Lower.bound = Lower.bound, Upper.bound = Upper.bound, 
        check.names = FALSE)
    return(pred_df)
}
get_pred.lmerMod <-
function (model, new_data, clevel, ...) 
{
    pred <- as.data.frame(predict(model, newdata = new_data, 
        se.fit = TRUE, allow.new.levels = TRUE))
    fit <- pred$fit
    se.fit <- pred$se.fit
    lower_bound <- fit - (qnorm(1 - (1 - clevel)/2) * se.fit)
    upper_bound <- fit + (qnorm(1 - (1 - clevel)/2) * se.fit)
    Prediction <- zapsmall(fit, digits = 4)
    Lower.bound <- zapsmall(lower_bound, digits = 4)
    Upper.bound <- zapsmall(upper_bound, digits = 4)
    pred_df <- data.frame(new_data, Prediction = Prediction, 
        Lower.bound = Lower.bound, Upper.bound = Upper.bound, 
        check.names = FALSE)
    return(pred_df)
}
get_pred.lrm <-
function (model, new_data, clevel, ...) 
{
    pred <- predict(model, newdata = new_data, se.fit = TRUE, 
        type = "lp")
    fit <- pred$linear.predictors
    se.fit <- pred$se.fit
    lower_bound <- fit - (qnorm(1 - (1 - clevel)/2) * se.fit)
    upper_bound <- fit + (qnorm(1 - (1 - clevel)/2) * se.fit)
    fit <- plogis(fit)
    lower_bound <- plogis(lower_bound)
    upper_bound <- plogis(upper_bound)
    Prediction <- zapsmall(fit, digits = 3)
    Lower.bound <- zapsmall(lower_bound, digits = 3)
    Upper.bound <- zapsmall(upper_bound, digits = 3)
    pred_df <- data.frame(new_data, Prediction = Prediction, 
        Lower.bound = Lower.bound, Upper.bound = Upper.bound, 
        check.names = FALSE)
    return(pred_df)
}
get_pred.ols <-
function (model, new_data, clevel, ...) 
{
    pred <- predict(model, newdata = new_data, se.fit = TRUE, 
        type = "lp")
    fit <- pred$linear.predictors
    se.fit <- pred$se.fit
    lower_bound <- fit - (qnorm(1 - (1 - clevel)/2) * se.fit)
    upper_bound <- fit + (qnorm(1 - (1 - clevel)/2) * se.fit)
    Prediction <- zapsmall(fit, digits = 3)
    Lower.bound <- zapsmall(lower_bound, digits = 3)
    Upper.bound <- zapsmall(upper_bound, digits = 3)
    pred_df <- data.frame(new_data, Prediction = Prediction, 
        Lower.bound = Lower.bound, Upper.bound = Upper.bound, 
        check.names = FALSE)
    return(pred_df)
}
get_pred_surv_curv <-
function (model, new_data) 
{
    UseMethod("get_pred_surv_curv")
}
get_pred_surv_curv.coxph <-
function (model, new_data) 
{
    survfit_obj <- survival::survfit(model, newdata = new_data)
    data_out <- data.frame(time = survfit_obj[["time"]], n.risk = survfit_obj[["n.risk"]], 
        surv = survfit_obj[["surv"]], event = I(1 - survfit_obj[["surv"]]))
    return(data_out)
}
get_pred_surv_curv.cph <-
function (model, new_data) 
{
    survfit_obj <- rms::survest(model, newdata = new_data)
    data_out <- data.frame(time = survfit_obj[["time"]], n.risk = survfit_obj[["n.risk"]], 
        surv = survfit_obj[["surv"]], event = I(1 - survfit_obj[["surv"]]))
    return(data_out)
}
get_range <-
function (model) 
{
    UseMethod("get_range")
}
get_range.coxph <-
function (model) 
{
    return(c(0, 1))
}
get_range.cph <-
function (model) 
{
    return(c(0, 1))
}
get_range.default <-
function (model) 
{
    NULL
}
get_range.glm <-
function (model) 
{
    model_family <- family(model)$family
    var_values <- stats::model.response(stats::model.frame(model))
    if (model_family == "gaussian") {
        range <- get_range.lm(model)
    }
    else if ((model_family == "binomial") || (model_family == 
        "quasibinomial")) {
        range <- c(0, 1)
    }
    else {
        range <- c(round(min(var_values, na.rm = TRUE), 2), round(max(var_values, 
            na.rm = TRUE), 2))
    }
    return(range)
}
get_range.Glm <-
function (model) 
{
    range <- get_range.glm(model)
    return(range)
}
get_range.lm <-
function (model) 
{
    response <- stats::model.response(stats::model.frame(model))
    mean_resp <- mean(response, na.rm = TRUE)
    sd_resp <- sd(response, na.rm = TRUE)
    range <- mean_resp + c(-3, 3) * sd_resp
    return(round(range, 2))
}
get_range.lmerMod <-
function (model) 
{
    get_range.lm(model)
}
get_range.lrm <-
function (model) 
{
    return(c(0, 1))
}
get_range.ols <-
function (model) 
{
    range <- get_range.lm(model)
    return(range)
}
get_summary <-
function (model, m.summary = c("raw", "formatted")) 
{
    UseMethod("get_summary")
}
get_summary.default <-
function (model, m.summary = c("raw", "formatted")) 
{
    m.summary <- match.arg(m.summary)
    if (m.summary == "raw") {
        return(summary(model))
    }
    else {
        return(broom::tidy(model))
    }
}
get_summary.lmerMod <-
function (model, m.summary = c("raw", "formatted")) 
{
    m.summary <- match.arg(m.summary)
    if (m.summary == "raw") {
        return(summary(model))
    }
    else {
        return(broom.mixed::tidy(model))
    }
}
get_summary.rms <-
function (model, m.summary = c("raw", "formatted")) 
{
    m.summary <- match.arg(m.summary)
    if (m.summary == "raw") {
        return(model)
    }
    else {
        return(model)
    }
}
resolve_DNlimits <-
function (DNlimits) 
{
    return(DNlimits)
}
resolve_DNtitle <-
function (DNtitle) 
{
    if (is.null(DNtitle)) {
        DNtitle <- "Dynamic Nomogram"
    }
    return(DNtitle)
}
resolve_DNxlab <-
function (DNxlab, model, ptype) 
{
    response_name <- get_xlab_response(model)
    if (is.null(DNxlab)) {
        if (inherits(model, "lrm")) {
            DNxlab <- "Probability"
        }
        else if (inherits(model, "glm") && any(model$family$family %in% 
            c("binomial", "quasibinomial"))) {
            DNxlab <- "Probability"
        }
        else if (inherits(model, c("coxph", "cph"))) {
            if (ptype == "st") {
                DNxlab <- "Survival probability"
            }
            else {
                DNxlab <- "Probability"
            }
        }
        else {
            DNxlab <- response_name
        }
    }
    return(DNxlab)
}
resolve_DNylab <-
function (DNylab) 
{
    return(DNylab)
}
resolve_KMtitle <-
function (KMtitle, ptype) 
{
    if (is.null(KMtitle)) {
        if (ptype == "st") {
            KMtitle <- "Estimated Survival Probability"
        }
        else {
            KMtitle <- "Estimated Probability"
        }
    }
    return(KMtitle)
}
resolve_KMxlab <-
function (KMxlab) 
{
    if (is.null(KMxlab)) {
        KMxlab <- "Follow Up Time"
    }
    return(KMxlab)
}
resolve_KMylab <-
function (KMylab, ptype) 
{
    if (is.null(KMylab)) {
        if (ptype == "st") {
            KMylab <- "S(t)"
        }
        else {
            KMylab <- "F(t)"
        }
    }
    return(KMylab)
}
