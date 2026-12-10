# This file is a generated template, your changes will not be overwritten

# Univariate time series(ARIMA)

# -------------------------------
# Lightweight Progress Bar (HTML)
# -------------------------------
progressBarH <- function(progress = 0, total = 100, message = '') {
  percentage <- round(progress / total * 100)
  width <- 400 * percentage / 100
  paste0(
    '<div style="text-align:center; padding:16px 0;">',
    '<div style="width:400px; height:20px; border:1px solid #ddd;',
    ' background:#f8f9fa; margin:0 auto; border-radius:6px;">',
    '<div style="width:', width, 'px; height:18px; background:#999;',
    ' border-radius:5px; transition:width 0.2s ease;"></div></div>',
    '<div style="margin-top:6px; font-size:12px; color:#666;">',
    message, ' (', percentage, '%)</div></div>'
  )
}

arimaClass <- if (requireNamespace('jmvcore', quietly = TRUE))
  R6::R6Class(
    "arimaClass",
    inherit = arimaBase,
    private = list(
      .htmlwidget = NULL,
      
      # ---------------------------
      # Residual diagnostics helper
      # ---------------------------
      .resid_diag_table = function(model, y_ts) {
        res <- stats::na.omit(stats::residuals(model))
        n   <- length(res)
        f   <- stats::frequency(y_ts)
        lag <- if (self$options$lbLag > 0) self$options$lbLag else max(10, 2 * f)
        
        fitdf <- forecast::modeldf(model)
        has_variation <- n > 1L && any(res != res[1L])
        lb_metric <- sprintf("Ljung-Box (lag=%d)", lag)
        lb <- list(statistic = NA_real_, parameter = NA_real_, p.value = NA_real_)

        if (lag <= fitdf || lag >= n) {
          lb_metric <- sprintf(
            "Ljung-Box unavailable (lag=%d, requires lag above %d and below %d)",
            lag, fitdf, n
          )
        } else if (!has_variation) {
          lb_metric <- "Ljung-Box unavailable (constant residuals)"
        } else {
          lb <- stats::Box.test(
            res,
            lag = lag,
            type = "Ljung-Box",
            fitdf = fitdf
          )
        }

        shap <- NULL
        if (n >= 3L && n <= 5000L && has_variation)
          shap <- stats::shapiro.test(res)
        
        out <- data.frame(
          Metric    = c(lb_metric,
                        if (!is.null(shap)) "Shapiro-Wilk normality" else NULL,
                        "Residual mean", "Residual sd"),
          Statistic = c(unname(lb$statistic),
                        if (!is.null(shap)) unname(shap$statistic) else NULL,
                        mean(res), stats::sd(res)),
          df        = c(unname(lb$parameter),
                        if (!is.null(shap)) NA_real_ else NULL,
                        NA_real_, NA_real_),
          p_value   = c(lb$p.value,
                        if (!is.null(shap)) shap$p.value else NULL,
                        NA_real_, NA_real_),
          check.names = FALSE
        )
        rownames(out) <- NULL
        out
      },
      # ---------------------------
      
      .withEnglishTimeLocale = function(expr) {
        old <- Sys.getlocale("LC_TIME")
        
        on.exit({
          try(Sys.setlocale("LC_TIME", old), silent = TRUE)
        }, add = TRUE)
        
        try(Sys.setlocale("LC_TIME", "C"), silent = TRUE)
        
        force(expr)
      },
      
      .init = function() {
        private$.htmlwidget <- HTMLWidget$new()
        
        if (is.null(self$options$dep) |
            is.null(self$options$dep1)) {
          self$results$instructions$setVisible(visible = TRUE)
        }
        
        self$results$instructions$setContent(private$.htmlwidget$generate_accordion(
          title = "Instructions",
          content = paste(
            '<div style="border: 2px solid #e6f4fe; border-radius: 15px; padding: 15px; background-color: #e6f4fe; margin-top: 10px;">',
            '<div style="text-align:justify;">',
            '<ul>',
            '<li><b>To run ARIMA,</b> remove the variables from the prophet analysis box.</li>',
            '<li>In order to perform a prophet analysis, the variables must be named <b>ds and y</b> respectively.</li>',
            '<li>Prophet analysis requires the date column to be in a specific format (%Y-%m-%d). Otherwise, an error occurs</li>',
            '<li>ARIMA options are classified by two factors; <b>Frequency</b>= the number of observations per unit of time. <b>Prediction</b>= number of periods for forecasting.</li>',
            '<li>The results of ARIMA were implemented with <b>auto.arima() and forecast() function</b> in R.</li>',
            '<li>The rationale of <b>forecast</b> R package is described in the <a href="https://cran.r-project.org/web/packages/forecast/vignettes/JSS2008.pdf" target = "_blank">documentation</a>.</li>',
            '<li>Feature requests and bug reports can be made on my <a href="https://github.com/hyunsooseol/snowCluster/issues" target="_blank">GitHub</a>.</li>',
            '</ul></div></div>'
          )
        ))
        
      },
      
      #---
      .run = function() {
        
        # -------- SIMPLE (ARIMA) --------
        if (self$options$mode == 'simple') {
          
          if (!isTRUE(self$options$run))
            return()
          
          if (is.null(self$options$dep)) return()
          
          # progress bar (simple 전용)
          self$results$progressBarHTML$setVisible(TRUE)
          self$results$progressBarHTML$setContent(progressBarH(5, 100, 'Preparing data...'))
          on.exit(self$results$progressBarHTML$setVisible(FALSE), add = TRUE)
          
          sim <- private$.computeSIMPLE()
          if (is.null(sim)) return()
          
          # plots state
          self$results$plot$setState(sim$ddata)
          
          #self$results$plot1$setState(sim$tsdata)
          self$results$plot1$setState(sim$predict)
          
          self$results$plot2$setState(sim$mymodel$residuals)
          self$results$plot3$setState(sim$predict)
          
          # coefficients table
          if (isTRUE(self$options$coef)) {
            table <- self$results$coef
            res <- private$.fun(model = sim$mymodel, dig = 4)
            res <- t(res)
            colnames(res)[1] <- 'Coefficients'
            res <- as.data.frame(res)
            lapply(rownames(res), function(name) {
              row <- list(co = res[name, 1], se = res[name, 2])
              table$addRow(rowKey = name, values = row)
            })
          }
          
          # fit table
          if (isTRUE(self$options$fit)) {
            table <- self$results$fit
            mo <- t(data.frame(
              LL   = sim$mymodel$loglik,
              AIC  = sim$mymodel$aic,
              AICc = sim$mymodel$aicc,
              BIC  = sim$mymodel$bic
            ))
            lapply(rownames(mo), function(name) {
              table$addRow(rowKey = name, values = list(value = mo[name, 1]))
            })
            ord  <- tryCatch(forecast::arimaorder(sim$mymodel),
                             error = function(e) stats::arimaorder(sim$mymodel))
            vals <- c(p=0L,d=0L,q=0L,P=0L,D=0L,Q=0L); vals[names(ord)] <- as.integer(ord)
            self$results$fit$setNote("Model",
                                     sprintf("ARIMA(%d,%d,%d)(%d,%d,%d)[%d]",
                                             vals["p"], vals["d"], vals["q"],
                                             vals["P"], vals["D"], vals["Q"],
                                             self$options$freq))
          }
          
          # prediction interval table
          if (isTRUE(self$options$point)) {
            table <- self$results$point
            pre <- as.data.frame(sim$predict)
            
            for (i in seq_len(nrow(pre))) {
              table$addRow(
                rowKey = paste0("t+", i),
                values = list(
                  po    = pre[i, 1],
                  lower = pre[i, 2],
                  upper = pre[i, 3]
                )
              )
            }
            
            table$setNote("Interval", sprintf("%d%% prediction interval", self$options$level))
          }
          
          # Residual Diagnostics (동적 행, 초기 숨김)
          if (isTRUE(self$options$resid)) {
            tbl <- self$results$resid$diagTable
            if (!is.null(tbl)) {
              tbl$setVisible(FALSE)
              tbl$deleteRows()
              
              diagdf <- private$.resid_diag_table(sim$mymodel, sim$tsdata)
              if (!is.null(diagdf) && nrow(diagdf) > 0) {
                for (i in seq_len(nrow(diagdf))) {
                  # Use blank cells for diagnostics that do not report a value.
                  values <- lapply(as.list(diagdf[i, , drop = FALSE]), function(value) {
                    if (is.na(value)) "" else value
                  })
                  tbl$addRow(rowKey = paste0("row", i), values = values)
                }
                tbl$setNote("Guide", paste(
                  "A Ljung-Box p-value below 0.05 indicates evidence of residual autocorrelation.",
                  "A Shapiro-Wilk p-value below 0.05 indicates evidence against residual normality."
                ))
                tbl$setVisible(TRUE)
              }
            }
          }
          
          # ACF/PACF states
          if (isTRUE(self$options$plot9))  self$results$plot9$setState(stats::na.omit(stats::residuals(sim$mymodel)))
          if (isTRUE(self$options$plot10)) self$results$plot10$setState(stats::na.omit(stats::residuals(sim$mymodel)))
          
          # Accuracy tables
          if (isTRUE(self$options$showAcc)) {
            acc <- tryCatch(forecast::accuracy(sim$mymodel),
                            error = function(e) forecast::accuracy(sim$predict))
            rn <- rownames(acc)
            useRow <- if ("Training set" %in% rn) "Training set" else rn[1]
            getm <- function(m) if (m %in% colnames(acc)) as.numeric(acc[useRow, m]) else NA_real_
            rmse <- getm("RMSE"); mae <- getm("MAE"); mape <- getm("MAPE")
            
            tr <- self$results$accTrain
            if (!is.null(tr)) {
              ok <- TRUE
              tryCatch({
                tr$setRow(1, list(Metric="RMSE", Value=round(rmse,4)))
                tr$setRow(2, list(Metric="MAE",  Value=round(mae,4)))
                tr$setRow(3, list(Metric="MAPE", Value=round(mape,4)))
              }, error=function(e) ok <<- FALSE)
              
              if (!ok) {
                tr$addRow(rowKey="RMSE", values=list(Metric="RMSE", Value=round(rmse,4)))
                tr$addRow(rowKey="MAE",  values=list(Metric="MAE",  Value=round(mae,4)))
                tr$addRow(rowKey="MAPE", values=list(Metric="MAPE", Value=round(mape,4)))
              }
              
              tr$setNote("Info", "Accuracy is calculated on the training series.")
            }
            
            cv <- self$results$accCV
            if (!is.null(cv)) {
              cv$setVisible(FALSE)
            }
          }
          
          # done
          self$results$progressBarHTML$setContent(progressBarH(100, 100, 'Done'))
        }
        
        # -------- COMPLEX (Prophet) --------
        if (self$options$mode == 'complex') {
          
          if (!isTRUE(self$options$run1))
            return()
          
          if (is.null(self$options$dep1) | is.null(self$options$time1)) return()
          
          # progress bar (complex 전용)
          self$results$progressBarHTML$setVisible(TRUE)
          self$results$progressBarHTML$setContent(progressBarH(5, 100, 'Preparing data for Prophet...'))
          on.exit(self$results$progressBarHTML$setVisible(FALSE), add = TRUE)
          
          com <- private$.computeCOM()
          if (is.null(com)) return()
          
          state <- list(com$m, com$forecast)
          self$results$plot4$setState(state)
          self$results$plot5$setState(state)
          self$results$plot6$setState(state)
          
          # done
          self$results$progressBarHTML$setContent(progressBarH(100, 100, 'Done'))
        }
      },
      
      .plot = function(image, ...) {
        if (is.null(image$state)) return(FALSE)
        plot(image$state); TRUE
      },
      
      .box = function(image, ggtheme, theme, ...) {
        dep  <- self$options$dep
        freq <- self$options$freq
        
        if (is.null(dep))
          return(FALSE)
        
        y <- self$data[[dep]]
        y <- as.numeric(y)
        y <- y[!is.na(y)]
        
        if (length(y) < 2)
          return(FALSE)
        
        tsdata <- stats::ts(y, frequency = freq)
        
        if (freq <= 1) {
          boxplot(
            as.numeric(tsdata),
            main = "Box plot",
            ylab = dep
          )
          return(TRUE)
        }
        
        cyc <- stats::cycle(tsdata)
        
        boxplot(
          split(as.numeric(tsdata), cyc),
          main = "Seasonal box plot",
          xlab = "Season",
          ylab = dep
        )
        
        TRUE
      },
      
      .plot1 = function(image1, ...) {
        if (is.null(image1$state)) return(FALSE)
        
        pred <- image1$state
        print(ggplot2::autoplot(pred))
        TRUE
      },
      
      .plot2 = function(image2, ...) {
        if (is.null(image2$state)) return(FALSE)
        print(plot(image2$state)); TRUE
      },
      
      .plot3 = function(image3, ...) {
        if (is.null(image3$state)) return(FALSE)
        print(plot(image3$state)); TRUE
      },
      
      .plot4 = function(image4, ...) {
        if (is.null(image4$state)) return(FALSE)
        m <- image4$state[[1]]; forecast <- image4$state[[2]]
        print(plot(m, forecast)); TRUE
      },
      
      .plot5 = function(image5, ...) {
        if (is.null(image5$state))
          return(FALSE)
        
        m <- image5$state[[1]]
        forecast <- image5$state[[2]]
        
        private$.withEnglishTimeLocale({
          prophet::prophet_plot_components(
            m,
            forecast,
            plot_cap = FALSE,
            uncertainty = TRUE
          )
        })
        
        TRUE
      },
      
      .plot6 = function(image6, ggtheme, theme, ...) {
        if (is.null(image6$state))
          return(FALSE)
        
        m <- image6$state[[1]]
        forecast <- image6$state[[2]]
        
        actual_df <- data.frame(
          ds = m$history$ds,
          y = m$history$y
        )
        
        expected_df <- data.frame(
          ds = forecast$ds,
          yhat = forecast$yhat
        )
        
        plot6 <- ggplot2::ggplot() +
          ggplot2::geom_smooth(
            data = actual_df,
            ggplot2::aes(
              x = ds,
              y = y,
              color = "Actual"
            ),
            se = FALSE
          ) +
          ggplot2::geom_smooth(
            data = expected_df,
            ggplot2::aes(
              x = ds,
              y = yhat,
              color = "Expected"
            ),
            se = FALSE
          ) +
          ggplot2::labs(
            title = "Actual vs Expected Values",
            x = "Date",
            y = "Value",
            color = " "
          ) +
          ggplot2::theme_bw()
        
        plot6 <- plot6 + ggtheme
        print(plot6)
        TRUE
      },
      
      # ---------------------------
      # ACF / PACF renderers
      # ---------------------------
      .plot9 = function(image, ...) {
        if (is.null(image$state)) return(FALSE)
        stats::acf(image$state, main = "Residuals ACF"); TRUE
      },
      .plot10 = function(image, ...) {
        if (is.null(image$state)) return(FALSE)
        stats::pacf(image$state, main = "Residuals PACF"); TRUE
      },
      # ---------------------------
      
      .computeSIMPLE = function() {
        dep  <- self$options$dep
        freq <- self$options$freq
        pred <- self$options$pred
        
        if (is.null(dep))
          return(NULL)
        
        y <- self$data[[dep]]
        y <- as.numeric(y)
        y <- y[!is.na(y)]
        
        if (length(y) < 3)
          stop("At least 3 non-missing observations are required.")
        
        # progress updates at heavy steps
        self$results$progressBarHTML$setContent(progressBarH(10, 100, 'Cleaning & structuring series...'))
        private$.checkpoint()
        
        tsdata <- stats::ts(y, frequency = freq)
        
        if (self$options$clean == 'TRUE')
          tsdata <- forecast::tsclean(tsdata)
        
        ddata <- NULL
        if (freq > 1 && length(tsdata) >= 2 * freq) {
          if (all(tsdata > 0, na.rm = TRUE)) {
            ddata <- stats::decompose(tsdata, "multiplicative")
          } else {
            ddata <- stats::decompose(tsdata, "additive")
          }
        }
        
        self$results$progressBarHTML$setContent(progressBarH(40, 100, 'Selecting ARIMA via auto.arima()...'))
        private$.checkpoint()
        mymodel <- forecast::auto.arima(tsdata, approximation = TRUE)
        
        self$results$progressBarHTML$setContent(progressBarH(75, 100, 'Forecasting...'))
        private$.checkpoint()
        predict <- forecast::forecast(mymodel, level = self$options$level, h = pred * freq)
        
        self$results$progressBarHTML$setContent(progressBarH(95, 100, 'Rendering results...'))
        private$.checkpoint()
        
        list(tsdata = tsdata, ddata = ddata, mymodel = mymodel, predict = predict)
      },
      
      .fun = function(model, dig) {
        # return matrix [coef; se]
        if (is.null(model$coef) || length(model$coef) == 0)
          return(matrix(numeric(0), nrow = 0, ncol = 0))
        
        cf <- round(model$coef, digits = dig)
        if (!is.null(model$var.coef) && NROW(model$var.coef)) {
          se <- rep(0, length(cf))
          if (!is.null(model$mask)) {
            se[model$mask] <- round(sqrt(diag(model$var.coef)), digits = dig)
          } else {
            se[] <- round(sqrt(diag(model$var.coef)), digits = dig)
          }
          out <- rbind(coef = cf, se = se)
        } else {
          out <- matrix(cf, nrow = 1, dimnames = list("coef", names(cf)))
        }
        mch <- match("intercept", colnames(out))
        if (is.null(model$xreg) && !is.na(mch)) colnames(out)[mch] <- "mean"
        out
      },
      
      .computeCOM = function() {
        time1 <- self$options$time1
        dep1  <- self$options$dep1
        
        if (is.null(time1) || is.null(dep1))
          return(NULL)
        
        data <- self$data[, c(time1, dep1), drop = FALSE]
        names(data) <- c("ds", "y")
        data <- jmvcore::naOmit(data)
        
        if (!inherits(data$ds, "Date")) {
          data$ds <- as.Date(data$ds)
        }
        
        data$y <- as.numeric(data$y)
        
        data <- data[!is.na(data$ds) & !is.na(data$y), , drop = FALSE]
        
        if (nrow(data) < 3)
          stop("At least 3 complete observations are required for Prophet.")
        
        # Prophet progress (few key steps only)
        self$results$progressBarHTML$setContent(progressBarH(10, 100, 'Cleaning & setting up Prophet...'))
        private$.checkpoint()
        
        self$results$progressBarHTML$setContent(progressBarH(40, 100, 'Fitting Prophet model...'))
        private$.checkpoint()
        
        m <- prophet::prophet(
          data,
          changepoint.prior.scale = 0.05,
          daily.seasonality = "auto",
          yearly.seasonality = "auto",
          weekly.seasonality = "auto"
        )
        
        self$results$progressBarHTML$setContent(progressBarH(75, 100, 'Forecasting with Prophet...'))
        private$.checkpoint()
        future <- prophet::make_future_dataframe(m,
                                                 periods = self$options$periods,
                                                 freq = self$options$unit)
        forecast <- predict(m, future)
        
        self$results$progressBarHTML$setContent(progressBarH(95, 100, 'Rendering Prophet results...'))
        private$.checkpoint()
        
        list(m = m, forecast = forecast)
      }
    )
  )