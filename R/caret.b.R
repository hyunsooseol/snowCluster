
caretClass <- if (requireNamespace('jmvcore', quietly = TRUE))
  R6::R6Class(
    "caretClass",
    inherit = caretBase,
    private = list(
      .allCache = NULL,
      .allCacheKey = NULL,
      .allCacheData = NULL,
      .compCache = NULL,
      .compCacheKey = NULL,
      .htmlwidget = NULL,
      .evalCache = NULL,
      .evalCacheKey = NULL,
      .evalFitCache = NULL,
      .evalFitCacheKey = NULL,
      .evalTestCache = NULL,
      .evalTestCacheKey = NULL,      
      
      #------------------------------------
      
      .init = function() {
        private$.htmlwidget <- HTMLWidget$new()
        
        if (is.null(self$options$dep) |
            is.null(self$options$covs)) {
          self$results$instructions$setVisible(visible = TRUE)
          
        }
        self$results$instructions$setContent(private$.htmlwidget$generate_accordion(
          title = "Instructions",
          content = paste(
            '<div style="border: 2px solid #e6f4fe; border-radius: 15px; padding: 15px; background-color: #e6f4fe; margin-top: 10px;">',
            '<div style="text-align:justify;">',
            '<ul>',
            '<li>Machine learning based on the <a href="https://topepo.github.io/caret/" target="_blank">caret R package</a>.</li>',
            '<li>The target variable must be categorical (non-numeric).</li>',
            '<li>Both numeric and categorical predictors can be used.</li>',
            '<li>Some ROC/calibration-related plots may not be available for certain models. If a plot is not displayed, try another model or uncheck that plot option.</li>',
            '<li>Feature requests and bug reports can be made on my <a href="https://github.com/hyunsooseol/snowCluster/issues" target="_blank">GitHub</a>.</li>',
            '</ul></div></div>'
            
          )
          
        ))
        
      },
      
      # MLeval prints plots internally even when only its return value is needed.
      # Use a private file device and restore the previous graphics device.
      .evalWithoutDisplay = function(...) {
        previous <- grDevices::dev.cur()
        tmp <- tempfile(fileext = ".pdf")
        device <- NULL
        on.exit({
          if (!is.null(device) && device %in% grDevices::dev.list())
            grDevices::dev.off(which = device)
          if (previous > 1L && previous %in% grDevices::dev.list())
            grDevices::dev.set(which = previous)
          unlink(tmp)
        }, add = TRUE)
        grDevices::pdf(file = tmp, width = 7, height = 7)
        device <- grDevices::dev.cur()
        MLeval::evalm(...)
      },

      .getEvalComp = function() {
        all <- private$.allCache
        
        if (is.null(all) || is.null(all$fit) || is.null(all$comp))
          return(NULL)
        
        if (!inherits(all$fit, "train") || !inherits(all$comp, "train"))
          return(NULL)
        
        if (is.null(self$options$cm1) || self$options$cm1 == "")
          return(NULL)
        
        key <- paste(
          private$.allCacheKey,
          self$options$method,
          self$options$cm1,
          class(all$fit)[1],
          class(all$comp)[1],
          sep = " | "
        )
        
        if (is.null(private$.evalCacheKey) || private$.evalCacheKey != key) {
          private$.evalCache <- private$.evalWithoutDisplay(
            list(all$fit, all$comp),
            gnames = c(self$options$method, self$options$cm1)
          )
          private$.evalCacheKey <- key
        }
        
        private$.evalCache
      },
      
      .getEvalFit = function() {
        all <- private$.allCache
        
        if (is.null(all) || is.null(all$fit))
          return(NULL)
        
        if (!inherits(all$fit, "train"))
          return(NULL)
        
        key <- paste(
          private$.allCacheKey,
          self$options$method,
          class(all$fit)[1],
          sep = " | "
        )
        
        if (is.null(private$.evalFitCacheKey) || private$.evalFitCacheKey != key) {
          private$.evalFitCache <- tryCatch(
            private$.evalWithoutDisplay(all$fit),
            error = function(e) NULL
          )
          private$.evalFitCacheKey <- key
        }
        
        private$.evalFitCache
      },
      
      .getEvalTest = function(roct) {
        if (is.null(roct))
          return(NULL)
        
        dep <- self$options$dep
        
        depDist <- ""
        if (!is.null(dep) && dep %in% names(roct)) {
          depDist <- paste(table(roct[[dep]], useNA = "ifany"), collapse = ",")
        }
        
        key <- paste(
          private$.allCacheKey,
          nrow(roct),
          paste(names(roct), collapse = ","),
          depDist,
          self$options$method,
          sep = " | "
        )
        
        if (is.null(private$.evalTestCacheKey) || private$.evalTestCacheKey != key) {
          private$.evalTestCache <- tryCatch(
            private$.evalWithoutDisplay(roct),
            error = function(e) NULL
          )
          private$.evalTestCacheKey <- key
        }
        
        private$.evalTestCache
      },
      
      #---------------------------------------------

      .curveState = function(p, calibration = FALSE) {
        if (is.null(p)) return(NULL)
        d <- p$data
        cols <- if (calibration) c('predmean', 'realmean', 'Group') else c('FPR', 'SENS', 'Group')
        if (!is.data.frame(d) || !all(cols %in% names(d))) return(NULL)
        d <- data.frame(x = d[[cols[1]]], y = d[[cols[2]]],
                        model = as.character(d[[cols[3]]]), stringsAsFactors = FALSE)
        d <- d[is.finite(d$x) & is.finite(d$y) & !is.na(d$model), , drop=FALSE]
        if (!nrow(d)) return(NULL)
        lev <- unique(d$model)
        labels <- lev
        sc <- p$scales$get_scales('colour')
        if (!is.null(sc)) {
          # Preserve MLeval's model/AUC legend labels where available.
          built <- tryCatch(ggplot2::ggplot_build(p), error=function(e) NULL)
          if (!is.null(built)) {
            trained <- built$plot$scales$get_scales('colour')
            if (!is.null(trained)) {
              breaks <- trained$get_breaks()
              labs <- trained$get_labels(breaks)
              if (length(breaks) == length(labs)) {
                ix <- match(lev, as.character(breaks))
                labels[!is.na(ix)] <- as.character(labs[ix[!is.na(ix)]])
              }
            }
          }
        }
        d$model <- factor(d$model, levels=lev)
        list(data=d, labels=labels, levels=lev, calibration=calibration,
             xlab=if(calibration) 'Predicted probability' else 'False positive rate',
             ylab=if(calibration) 'True probability in each bin' else 'True positive rate')
      },

      # Store only ROC coordinates and the original MLeval AUC for each group.
      # The displayed label is part of the data, not a transient scale setting.
      .rocState = function(ev, modelName = NULL) {
        if (is.null(ev) || is.null(ev$roc)) return(NULL)
        d <- ev$roc$data
        if (!is.data.frame(d) || !all(c('FPR', 'SENS', 'Group') %in% names(d)))
          return(NULL)
        d <- data.frame(x = d$FPR, y = d$SENS,
                        model = as.character(d$Group), stringsAsFactors = FALSE)
        d <- d[is.finite(d$x) & is.finite(d$y) & !is.na(d$model), , drop = FALSE]
        if (!nrow(d)) return(NULL)

        groups <- unique(d$model)
        # Match by the actual MLeval group key, never by curve/legend position.
        metricNames <- names(ev$optres)
        groups <- unique(c(intersect(metricNames, groups), groups))
        labels <- setNames(groups, groups)
        originalScale <- ev$roc$scales$get_scales('colour')
        originalLabels <- if (!is.null(originalScale)) originalScale$labels else NULL
        for (group in groups) {
          model <- if (length(groups) == 1L && !is.null(modelName))
            as.character(modelName)[1L] else group
          auc <- NA_real_
          for (result in list(ev$optres, ev$stdres)) {
            metrics <- result[[group]]
            if (!is.null(metrics) && 'AUC-ROC' %in% rownames(metrics) &&
                'Score' %in% colnames(metrics)) {
              value <- suppressWarnings(as.numeric(as.character(metrics['AUC-ROC', 'Score'])))
              if (length(value) == 1L && is.finite(value)) {
                auc <- value
                break
              }
            }
          }
          if (is.finite(auc)) {
            labels[[group]] <- paste0(model, '\nAUC-ROC = ', format(auc, trim = TRUE))
          } else if (is.character(originalLabels)) {
            prefix <- paste0(group, '\n')
            hit <- which(startsWith(originalLabels, prefix))
            if (length(hit))
              labels[[group]] <- paste0(model, substring(originalLabels[hit[1L]], nchar(group) + 1L))
            else
              labels[[group]] <- paste0(model, '\nAUC-ROC = NA')
          } else {
            labels[[group]] <- paste0(model, '\nAUC-ROC = NA')
          }
        }
        # Embed the full display labels in the persistent data itself.
        d$legend <- unname(labels[d$model])
        list(data = d, levels = groups, labels = unname(labels[groups]),
             colours = rep(c('red', '#7561C4'), length.out = length(groups)))
      },

      # Dedicated renderer: no evaluation, model fitting or external device.
      .renderROC = function(image) {
        st <- image$state
        if (is.null(st) || is.null(st$data) || !nrow(st$data)) return(FALSE)
        d <- st$data
        if (!all(c('x', 'y', 'model') %in% names(d))) return(FALSE)
        if (is.null(d$legend)) {
          # Compatibility with earlier saved states; missing AUC requires a fresh run.
          d$legend <- if (length(st$levels) == length(st$labels))
            as.character(st$labels[match(as.character(d$model), st$levels)]) else as.character(d$model)
        }
        lev <- unique(as.character(st$labels))
        lev <- unique(c(lev[lev %in% d$legend], as.character(d$legend)))
        lev <- lev[!is.na(lev)]
        if (!length(lev)) return(FALSE)
        d$legend <- factor(as.character(d$legend), levels = lev)
        colours <- st$colours
        if (is.null(colours) || length(colours) != length(lev))
          colours <- rep(c('red', '#7561C4'), length.out = length(lev))
        p <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = y, colour = legend, group = model)) +
          ggplot2::geom_line(size = 0.9) +
          ggplot2::geom_abline(intercept = 0, slope = 1, colour = 'grey70', size = 0.6) +
          ggplot2::scale_colour_manual(values = setNames(colours, lev), breaks = lev, name = NULL) +
          ggplot2::coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
          ggplot2::labs(x = 'False positive rate', y = 'True positive rate') +
          ggplot2::theme_bw() +
          ggplot2::theme(panel.grid = ggplot2::element_blank(),
                         legend.title = ggplot2::element_blank(),
                         axis.text.x = ggplot2::element_text(angle = 90, vjust = 0.5, hjust = 1))
        print(p)
        TRUE
      },

      .renderCurve = function(image, ggtheme = NULL) {
        st <- image$state
        if (is.null(st) || !nrow(st$data)) return(FALSE)
        p <- ggplot2::ggplot(st$data, ggplot2::aes(x=x, y=y, colour=model, group=model)) +
          ggplot2::geom_abline(intercept=0, slope=1, colour='grey60') +
          ggplot2::geom_line() +
          ggplot2::scale_colour_discrete(breaks=st$levels, labels=st$labels) +
          ggplot2::labs(x=st$xlab, y=st$ylab, colour='Group')
        if (isTRUE(st$calibration)) p <- p + ggplot2::geom_point()
        p <- p + ggplot2::coord_cartesian(xlim=c(0,1), ylim=c(0,1))
        if (!is.null(ggtheme)) p <- p + ggtheme
        print(p)
        TRUE
      },

      .saveMLPlots = function(fit) {
        for (nm in c('plot','plot2','plot4','plot8')) self$results[[nm]]$setState(NULL)
        if (isTRUE(self$options$plot) || isTRUE(self$options$plot4)) {
          ev <- tryCatch(private$.getEvalComp(), error=function(e) NULL)
          if (isTRUE(self$options$plot))
            self$results$plot$setState(private$.rocState(ev))
          if (isTRUE(self$options$plot4))
            self$results$plot4$setState(private$.curveState(ev$cc, TRUE))
        }
        if (isTRUE(self$options$plot8)) {
          ev <- tryCatch(private$.getEvalFit(), error=function(e) NULL)
          self$results$plot8$setState(private$.rocState(ev, self$options$method))
        }
        if (isTRUE(self$options$plot2) && inherits(fit, 'train')) {
          params <- intersect(names(fit$bestTune), names(fit$results))
          metric <- fit$metric
          if (length(params) && length(metric)==1L && metric %in% names(fit$results)) {
            self$results$plot2$setState(list(data=fit$results[,unique(c(params,metric)),drop=FALSE],
                                            params=params, metric=metric))
          }
        }
      },

      .fillModelInfo = function(fit) {
        if (!inherits(fit,'train') || !is.data.frame(fit$results)) return(invisible(NULL))
        tab <- self$results$text
        d <- fit$results
        params <- intersect(names(fit$bestTune), names(d))
        cols <- c(params, setdiff(names(d), params))
        for (nm in cols) {
          numeric <- is.numeric(d[[nm]])
          tab$addColumn(name=nm, title=nm, type=if(numeric) 'number' else 'text')
        }
        best <- rep(TRUE,nrow(d))
        if (!length(params)) best[] <- FALSE
        for (nm in params) {
          v <- d[[nm]]; target <- fit$bestTune[[nm]][1]
          same <- if (is.numeric(v) && is.numeric(target))
            abs(v-target) <= sqrt(.Machine$double.eps)*pmax(1,abs(v),abs(target)) else
            as.character(v)==as.character(target)
          best <- best & !is.na(same) & same
        }
        for (i in seq_len(nrow(d))) {
          row <- lapply(d[i,cols,drop=FALSE], function(v) if(is.factor(v)) as.character(v) else v)
          key <- as.character(i)
          tab$addRow(rowKey=key,values=row)
          if (isTRUE(best[i]) && length(cols))
            tab$addFootnote(rowKey=key,col=if(fit$metric %in% cols) fit$metric else cols[1],
                            note='Optimal tuning parameters selected by caret.')
        }
      },

      # Keep ML randomness and ranger thread settings local to this analysis.
      .withMLSeed = function(seed, code) {
        oldKind <- RNGkind()
        hadSeed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
        if (hadSeed)
          oldSeed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
        oldThreads <- Sys.getenv("R_RANGER_NUM_THREADS", unset = NA_character_)
        oldOptions <- options(ranger.num.threads = 1L)
        on.exit({
          if (is.na(oldThreads)) {
            Sys.unsetenv("R_RANGER_NUM_THREADS")
          } else {
            Sys.setenv(R_RANGER_NUM_THREADS = oldThreads)
          }
          options(oldOptions)
          do.call(RNGkind, as.list(oldKind))
          if (hadSeed) {
            assign(".Random.seed", oldSeed, envir = .GlobalEnv)
          } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
            rm(list = ".Random.seed", envir = .GlobalEnv)
          }
        }, add = TRUE)
        Sys.setenv(R_RANGER_NUM_THREADS = "1")
        set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion",
                 sample.kind = "Rejection")
        force(code)
      },

      # Use caret's native resampling rules and share the exact training indices.
      .makeMLControl = function(y, method, number, repeats, p) {
        index <- private$.withMLSeed(1236L, switch(
          method,
          cv = caret::createFolds(y, k = number, returnTrain = TRUE),
          repeatedcv = caret::createMultiFolds(y, k = number, times = repeats),
          boot = caret::createResample(y, times = number),
          boot_all = caret::createResample(y, times = number),
          stop("Unsupported ML resampling method: ", method)
        ))
        # Let caret generate correctly sized per-fit seeds from a fixed RNG state.
        # This handles model-specific tuning grids and the extra boot_all fit.
        caret::trainControl(
          method = method,
          number = number,
          repeats = repeats,
          p = p,
          classProbs = TRUE,
          savePredictions = TRUE,
          index = index,
          seeds = NULL,
          allowParallel = FALSE
        )
      },

      .run = function() {
        
        if (!isTRUE(self$options$run))
          return()
        
        
        if (is.null(self$options$dep) ||
            length(self$options$covs) < 2)
          return()
        
        # Show progress spinner
        self$results$progressBarHTML$setVisible(TRUE)
        self$results$progressBarHTML$setContent(
          appleSpinnerH('Performing ML model...')
        )
        private$.checkpoint()
        
        
        
        trans <- self$options$trans
        mecon <- self$options$mecon
        repeats <- self$options$repeats
        number <- self$options$number
        tune <- self$options$tune
        per <- self$options$per
        method <- self$options$method
        cm1 <- self$options$cm1
        #ml <- self$options$ml
        me <- self$options$me
        rep <- self$options$rep
        num <- self$options$num
        tune1 <- self$options$tune1
        
        data <- self$data
        dep <- self$options$dep
        covs <- self$options$covs
        facs <- self$options$facs
        
        mainKey <- paste(
          dep,
          paste(covs, collapse = ","),
          paste(facs, collapse = ","),
          per,
          trans,
          mecon,
          method,
          identical(method, "ranger") && isTRUE(self$options$plot1),
          cm1,
          self$options$plot,
          self$options$plot4,
          number,
          repeats,
          tune,
          sep = " | "
        )
        
        # Invalidate fitted models when selected data values or row order change.
        currentData <- data[, unique(c(dep, covs, facs)), drop = FALSE]
        if (is.null(private$.allCacheKey) || private$.allCacheKey != mainKey ||
            !identical(private$.allCacheData, currentData)) {
          private$.allCache <- NULL
          private$.allCacheKey <- mainKey
          private$.allCacheData <- currentData
          
          private$.compCache <- NULL
          private$.compCacheKey <- NULL
          
          private$.evalCache <- NULL
          private$.evalCacheKey <- NULL
          
          private$.evalFitCache <- NULL
          private$.evalFitCacheKey <- NULL
          
          private$.evalTestCache <- NULL
          private$.evalTestCacheKey <- NULL
        }
        
        
        if (is.null(private$.allCache)) {
          private$.allCache <- private$.withMLSeed(1234L, private$.computeFIT())
        }
        all <- private$.allCache        
        
        compKey <- paste(
          dep,
          paste(covs, collapse = ","),
          paste(facs, collapse = ","),
          per,
          trans,
          paste(strsplit(self$options$ml, ",")[[1]], collapse = ","),
          me,
          num,
          rep,
          self$options$tune1,
          sep = " | "
        )
        
        if (is.null(private$.compCacheKey) || private$.compCacheKey != compKey) {
          private$.compCache <- NULL
          private$.compCacheKey <- compKey
        }
        
        # Model information-----------
        private$.fillModelInfo(all$fit)
        private$.saveMLPlots(all$fit)
        
        # Compare models--------------
        if (isTRUE(self$options$accu) || isTRUE(self$options$kapp) || isTRUE(self$options$plot7)) {
          
          if (is.null(private$.compCache)) {
            ctrl.comp <- private$.makeMLControl(
              y = all$train[[dep]], method = me, number = num,
              repeats = rep, p = per
            )
            
            algorithmList <- strsplit(self$options$ml, ',')[[1]]
            
            models <- private$.withMLSeed(1237L, caretEnsemble::caretList(
              all$formula,
              data = all$train,
              trControl = ctrl.comp,
              methodList = algorithmList,
              tuneLength = tune1
            ))
            
            results <- caret::resamples(models)
            
            private$.compCache <- list(
              results = results,
              summary = summary(results)
            )
          }
          
          results <- private$.compCache$results
          res <- private$.compCache$summary
          
          # Accuracy Table---------
          if (isTRUE(self$options$accu)) {
            table <- self$results$mf$accu
            accu <- as.data.frame(res$statistics$Accuracy)
            
            lapply(rownames(accu), function(name) {
              row <- list(
                min = accu[name, 1],
                q1  = accu[name, 2],
                med = accu[name, 3],
                me  = accu[name, 4],
                q3  = accu[name, 5],
                max = accu[name, 6],
                na  = accu[name, 7]
              )
              table$addRow(rowKey = name, values = row)
            })
          }
          
          # kappa Table---------
          if (isTRUE(self$options$kapp)) {
            table <- self$results$mf$kapp
            kapp <- as.data.frame(res$statistics$Kappa)
            
            lapply(rownames(kapp), function(name) {
              row <- list(
                min = kapp[name, 1],
                q1  = kapp[name, 2],
                med = kapp[name, 3],
                me  = kapp[name, 4],
                q3  = kapp[name, 5],
                max = kapp[name, 6],
                na  = kapp[name, 7]
              )
              table$addRow(rowKey = name, values = row)
            })
          }
          
          # box plots for model comparison----
          if (isTRUE(self$options$plot7)) {
            image7 <- self$results$plot7
            image7$setState(results)
          }
        }
        
        
        # Variable importance plot----------
        if (isTRUE(self$options$plot1)) {
          
          vi <- tryCatch(
            private$.withMLSeed(1238L, caret::varImp(all$fit)),
            error = function(e) NULL
          )
          
          image1 <- self$results$plot1
          
          if (!is.null(vi)) {
            image1$setState(vi)
          } else {
            image1$setState(NULL)
          }
        }
        
        #TRAINING SET#############################
        
        # Save: Prediction with train model -----------
        if (isTRUE(self$options$pred)) {
          covs <- self$options$covs
          facs <- self$options$facs
          new_data <- jmvcore::select(self$data, c(covs, facs))
          new_data <- jmvcore::naOmit(new_data)
          
          for (cov in covs)
            new_data[[cov]] <- jmvcore::toNumeric(new_data[[cov]])
          
          for (fac in facs)
            new_data[[fac]] <- as.factor(new_data[[fac]])
          
          # same preprocessing as training
          if (!is.null(all$preProcValues))
            new_data <- predict(all$preProcValues, new_data)
          
          # same dummy coding as training
          if (!is.null(all$dummies_model))
            new_data <- data.frame(predict(all$dummies_model, newdata = new_data))
          
          pred <- private$.withMLSeed(1239L, predict(all$fit, new_data))
          
          self$results$pred$setValues(pred)
          self$results$pred$setRowNums(rownames(new_data))
        }
        
        # Predict with train set-----------------
        pred.tr <- private$.withMLSeed(1239L, predict(all$fit, all$train))
        
        # # Confusion matrix(train set)---------------------------
        # # Use positive parameter only if it's specified and valid
        # if (!is.null(self$options$positive1) && 
        #     self$options$positive1 != "" && 
        #     self$options$positive1 %in% levels(all$train[[dep]])) {
        #   eval.tr <- caret::confusionMatrix(pred.tr, 
        #                                     all$train[[dep]],
        #                                     positive = self$options$positive1)
        # } else {
        #   eval.tr <- caret::confusionMatrix(pred.tr, all$train[[dep]])
        # }
        # 
        # if (isTRUE(self$options$tra)) {
        #   table <- self$results$tra
        #   tab.tr <- eval.tr$table
        #   res1.tr <- as.matrix(tab.tr)
        #   names <- dimnames(res1.tr)[[1]]
        #   for (name in names) {
        #     table$addColumn(name = paste0(name),
        #                     type = 'Integer',
        #                     superTitle = 'Predicted')
        #   }
        #   for (name in names) {
        #     row <- list()
        #     for (j in seq_along(names)) {
        #       row[[names[j]]] <- res1.tr[name, j]
        #     }
        #     table$addRow(rowKey = name, values = row)
        #   }
        # }
        # Confusion matrix (train set) ---------------------------
        
        # 1. 실제/예측값 factor 변환 및 levels 통일
        actual <- as.factor(all$train[[dep]])
        predicted <- as.factor(pred.tr)
        common_levels <- union(levels(actual), levels(predicted))
        actual <- factor(actual, levels = common_levels)
        predicted <- factor(predicted, levels = common_levels)
        
        # 2. positive 값이 실제 존재하는지 확인
        positive <- self$options$positive
        
        use_positive_train <- !is.null(positive) &&
          positive != "" &&
          positive %in% common_levels
        
        # 3. confusionMatrix 실행
        if (use_positive_train) {
          eval.tr <- caret::confusionMatrix(
            predicted,
            actual,
            positive = positive
          )
        } else {
          eval.tr <- caret::confusionMatrix(
            predicted,
            actual
          )
        }
        
        
        # 결과 테이블 생성 (행=Prediction, 열=Reference(Actual))
        if (isTRUE(self$options$tra)) {
          table <- self$results$tra
          tab.tr <- eval.tr$table
          res1.tr <- as.matrix(tab.tr)
          pred_names <- dimnames(res1.tr)[[1]]     # Prediction(행)
          actual_names <- dimnames(res1.tr)[[2]]   # Reference(열)
          
          # 열 생성: Reference(실제값) 명확히 표기
          for (name in actual_names) {
            table$addColumn(
              name = paste0(name),
              type = 'Integer',
              superTitle = 'Reference'
            )
          }
          # 행 추가: Prediction(예측값) 명확히 표기
          for (i in seq_along(pred_names)) {
            row <- list()
            for (j in seq_along(actual_names)) {
              row[[actual_names[j]]] <- res1.tr[pred_names[i], actual_names[j]]
            }
            table$addRow(rowKey = pred_names[i], values = row)
          }
        }        
        # Overall statistics with training set-----------
        if (isTRUE(self$options$over1)) {
          table <- self$results$over1
          row <- list(
            accu = eval.tr[["overall"]][1],
            lower = eval.tr[["overall"]][3],
            upper = eval.tr[["overall"]][4],
            kappa = eval.tr[["overall"]][2]
          )
          table$setRow(rowNo = 1, values = row)
        }
        
        # Statistics by class WITH training set-----------
        if (isTRUE(self$options$cla1)) {
          table <- self$results$cla1
          
          cla1 <- eval.tr[["byClass"]]
          
          if (is.vector(cla1)) {
            cla1 <- as.data.frame(
              t(cla1),
              check.names = FALSE
            )
            
            positive_label_train <- if (use_positive_train) {
              positive
            } else {
              common_levels[1]
            }
            
            rownames(cla1) <- paste0("Class: ", positive_label_train)
            
          } else {
            cla1 <- as.data.frame(
              cla1,
              check.names = FALSE
            )
          }
          
          names <- rownames(cla1)
          dims <- colnames(cla1)
          
          for (dim in dims) {
            table$addColumn(
              name = dim,
              type = 'number'
            )
          }
          
          for (name in names) {
            row <- list()
            
            for (j in seq_along(dims)) {
              row[[dims[j]]] <- cla1[name, dims[j]]
            }
            
            table$addRow(
              rowKey = name,
              values = row
            )
          }
        }
        
        # Predict with test set-----------------
        pred <- private$.withMLSeed(1239L, predict(all$fit, all$test))
        
        # ROC curve with test set------
        if (self$options$plot3 == TRUE) {
          pro <- private$.withMLSeed(1239L, predict(all$fit, all$test, type = 'prob'))
          roct <- data.frame(pro, 
                             all$test[[dep]], 
                             Group = self$options$method)
          
          image3 <- self$results$plot3
          image3$setState(roct)
        }
        
        # Confusion matrix (test set) ---------------------------
        # Predict with test set-----------------
        pred <- private$.withMLSeed(1239L, predict(all$fit, all$test))
        
        # 1. 실제/예측값 factor 변환 및 levels 통일 (train과 동일)
        actual.test <- as.factor(all$test[[dep]])
        predicted.test <- as.factor(pred)
        common_levels.test <- union(levels(actual.test), levels(predicted.test))
        actual.test <- factor(actual.test, levels = common_levels.test)
        predicted.test <- factor(predicted.test, levels = common_levels.test)
        
        # 2. positive 값이 실제 존재하는지 확인
        positive <- self$options$positive
        
        use_positive_test <- !is.null(positive) &&
          positive != "" &&
          positive %in% common_levels.test
        
        # 3. confusionMatrix 실행
        if (use_positive_test) {
          eval <- caret::confusionMatrix(
            predicted.test,
            actual.test,
            positive = positive
          )
        } else {
          eval <- caret::confusionMatrix(
            predicted.test,
            actual.test
          )
        }
        
        # 4. caret 구조(행=Prediction, 열=Reference)로 표 생성
        if (isTRUE(self$options$tes)) {
          table <- self$results$tes
          tab <- eval$table
          res1 <- as.matrix(tab)
          pred_names <- dimnames(res1)[[1]]    # Prediction (행)
          actual_names <- dimnames(res1)[[2]]  # Reference (열)
          
          # 열 생성: Reference(실제값) 명확히 표기
          for (name in actual_names) {
            table$addColumn(
              name = paste0(name),
              type = 'Integer',
              superTitle = 'Reference'
            )
          }
          # 행 추가: Prediction(예측값) 명확히 표기
          for (i in seq_along(pred_names)) {
            row <- list()
            for (j in seq_along(actual_names)) {
              row[[actual_names[j]]] <- res1[pred_names[i], actual_names[j]]
            }
            table$addRow(rowKey = pred_names[i], values = row)
          }
        }
        
        # Overall statistics with test data-----------
        if (isTRUE(self$options$over)) {
          table <- self$results$over
          
          row <- list(
            accu = eval[["overall"]][1],
            lower = eval[["overall"]][3],
            upper = eval[["overall"]][4],
            kappa = eval[["overall"]][2]
          )
          
          table$setRow(rowNo = 1, values = row)
        }
        
        # Statistics by class with test set-----------
        if (isTRUE(self$options$cla)) {
          table <- self$results$cla
          
          cla <- eval[["byClass"]]
          
          if (is.vector(cla)) {
            cla <- as.data.frame(
              t(cla),
              check.names = FALSE
            )
            
            positive_label_test <- if (use_positive_test) {
              positive
            } else {
              common_levels.test[1]
            }
            
            rownames(cla) <- paste0("Class: ", positive_label_test)
            
          } else {
            cla <- as.data.frame(
              cla,
              check.names = FALSE
            )
          }
          
          names <- rownames(cla)
          dims <- colnames(cla)
          
          for (dim in dims) {
            table$addColumn(
              name = dim,
              type = 'number'
            )
          }
          
          for (name in names) {
            row <- list()
            
            for (j in seq_along(dims)) {
              row[[dims[j]]] <- cla[name, dims[j]]
            }
            
            table$addRow(
              rowKey = name,
              values = row
            )
          }
        }
        
        # Feature plot-----------
        if (isTRUE(self$options$plot5) || isTRUE(self$options$plot6)) {
          data <- self$data
          dep <- self$options$dep
          covs <- self$options$covs
          
          for (cov in covs)
            data[[cov]] <- jmvcore::toNumeric(data[[cov]])
          
          data[[dep]] <- as.factor(data[[dep]])
          data <- na.omit(data)
          
          image5 <- self$results$plot5
          image5$setState(data)
          
          image6 <- self$results$plot6
          image6$setState(data)
        }
        
        self$results$progressBarHTML$setVisible(FALSE)
        
      },
      
      #Plot functions---
      
      .plot5 = function(image5, ...) {
        if (is.null(image5$state))
          return(FALSE)
        
        data <- image5$state
        covs <- self$options$covs
        dep <- self$options$dep
        
        plot5 <- caret::featurePlot(
          x = data[, covs],
          y = data[[dep]],
          plot = "box",
          strip = lattice::strip.custom(par.strip.text = list(cex = .7)),
          scales = list(
            x = list(relation = "free"),
            y = list(relation = "free")
          )
        )
        print(plot5)
        TRUE
      },
      
      .plot6 = function(image6, ...) {
        if (is.null(image6$state))
          return(FALSE)
        
        data <- image6$state
        covs <- self$options$covs
        dep <- self$options$dep
        
        plot6 <- caret::featurePlot(
          x = data[, covs],
          y = data[[dep]],
          plot = "density",
          strip = lattice::strip.custom(par.strip.text = list(cex = .7)),
          scales = list(
            x = list(relation = "free"),
            y = list(relation = "free")
          )
        )
        print(plot6)
        TRUE
      },
      
      .plot = function(image, ggtheme = NULL, ...) {
        private$.renderROC(image)
      },

      .plot4 = function(image4, ggtheme = NULL, ...) {
        private$.renderCurve(image4, ggtheme)
      },

      .plot2 = function(image2, ggtheme = NULL, theme = NULL, ...) {
        st <- image2$state
        if (is.null(st) || !nrow(st$data)) return(FALSE)
        d <- st$data
        d$x <- d[[st$params[1]]]
        d$y <- d[[st$metric]]
        other <- st$params[-1]
        d$model <- if(length(other)) do.call(interaction,c(lapply(other,function(nm)
          paste0(nm,'=',d[[nm]])),list(drop=TRUE,sep=', '))) else factor('Model')
        p <- ggplot2::ggplot(d,ggplot2::aes(x=x,y=y,group=model,colour=model)) +
          ggplot2::geom_point() + ggplot2::labs(x=st$params[1],y=st$metric,colour='Tuning parameters')
        if(is.numeric(d$x)) p <- p + ggplot2::geom_line()
        if(!length(other)) p <- p + ggplot2::guides(colour='none')
        if(!is.null(ggtheme)) p <- p + ggtheme
        print(p)
        TRUE
      },

      .plot1 = function(image1, ...) {
        if (is.null(image1$state))
          return(FALSE)
        
        vi <- image1$state
        
        plot1 <- tryCatch(
          plot(vi),
          error = function(e) NULL
        )
        
        if (is.null(plot1))
          return(FALSE)
        
        print(plot1)
        TRUE
      },
      
      .plot3 = function(image3, ...) {
        if (is.null(image3$state))
          return(FALSE)
        
        roct <- image3$state
        res <- private$.getEvalTest(roct)
        if (is.null(res) || is.null(res$roc))
          return(FALSE)
        
        plot3 <- res$roc
        print(plot3)
        TRUE
      },
      
      .plot7 = function(image7, ...) {
        if (is.null(image7$state))
          return(FALSE)
        
        res <- image7$state
        scales <- list(x = list(relation = "free"),
                       y = list(relation = "free"))
        
        plot7 <- lattice::bwplot(res, scales = scales)
        print(plot7)
        TRUE
      },
      
      .plot8 = function(image8, ggtheme = NULL, ...) {
        private$.renderROC(image8)
      },

      .computeFIT = function() {
        trans <- self$options$trans
        mecon <- self$options$mecon
        repeats <- self$options$repeats
        number <- self$options$number
        tune <- self$options$tune
        per <- self$options$per
        method <- self$options$method
        cm1 <- self$options$cm1
        
        data <- self$data
        dep <- self$options$dep
        covs <- self$options$covs
        facs <- self$options$facs
        
        # Use only variables selected in the analysis
        vars <- unique(c(dep, covs, facs))
        data <- data[, vars, drop = FALSE]
        
        # data cleaning---------------
        for (fac in facs)
          data[[fac]] <- as.factor(data[[fac]])
        
        for (cov in covs)
          data[[cov]] <- jmvcore::toNumeric(data[[cov]])
        
        data[[dep]] <- as.factor(data[[dep]])
        data <- na.omit(data)
        
        #formula <- as.formula(paste0(self$options$dep, " ~ ."))
        formula <- as.formula(
          paste0(jmvcore::composeTerm(self$options$dep), " ~ .")
        )
        
        # Create Train/test dataset using caret package-----------------
        set.seed(1234)
        split1 <- caret::createDataPartition(data[[dep]], p = per, list = F)
        train1 <- data[split1, ]
        test1 <- data[-split1, ]
        
        # Transformed dataset
        set.seed(1235L)
        preProcValues <- caret::preProcess(train1, method = trans)
        self$results$text1$setContent(preProcValues)
        
        train <- predict(preProcValues, train1)
        test  <- predict(preProcValues, test1)
        
        # Dummy coding for factors vars
        dummies_model <- NULL
        if (!is.null(facs) && length(facs) > 0) {
          dummy_formula <- stats::as.formula("~ .")
          
          x_train <- train[, c(covs, facs), drop = FALSE]
          x_test  <- test[, c(covs, facs), drop = FALSE]
          
          dummies_model <- caret::dummyVars(dummy_formula, data = x_train, fullRank = TRUE)
          
          train_x <- predict(dummies_model, newdata = x_train)
          test_x  <- predict(dummies_model, newdata = x_test)
          
          train <- data.frame(train_x)
          test  <- data.frame(test_x)
          
          train[[dep]] <- train1[[dep]]
          test[[dep]]  <- test1[[dep]]
        }
        
        # trainControl function-----------
        ctrl <- private$.makeMLControl(
          y = train[[dep]], method = mecon, number = number,
          repeats = repeats, p = per
        )
        
        # Training dataset---------------
        if (identical(method, "ranger") && isTRUE(self$options$plot1)) {
          fit <- private$.withMLSeed(1237L, caret::train(
            formula,
            data = train,
            method = method,
            tuneLength = tune,
            trControl = ctrl,
            importance = "permutation"
          ))
        } else {
          fit <- private$.withMLSeed(1237L, caret::train(
            formula,
            data = train,
            method = method,
            tuneLength = tune,
            trControl = ctrl
          ))
        }
        
        # Compare ROC/calibration model: only when needed
        need_comp <- isTRUE(self$options$plot) || isTRUE(self$options$plot4)
        
        comp <- NULL
        if (need_comp && !is.null(cm1) && nzchar(cm1)) {
          comp <- private$.withMLSeed(1237L, caret::train(
            formula,
            data = train,
            method = cm1,
            tuneLength = tune,
            trControl = ctrl
          ))
        }
        
        retlist <- list(
          formula = formula,
          train = train,
          test = test,
          fit = fit,
          comp = comp,
          preProcValues = preProcValues,
          dummies_model = if (!is.null(facs) && length(facs) > 0) dummies_model else NULL
        )
        
        return(retlist)
      }   
    )
  )

# Progress Bar HTML  (R/progressBarH.R)
appleSpinnerH <- function(message = '') {
  paste0(
    '<div style="text-align:center;padding:24px;">',
    
    '<style>',
    '@keyframes snowsoftAppleDotPulse {',
    '0%, 80%, 100% { transform: scale(0.72); opacity: 0.55; }',
    '40% { transform: scale(1.20); opacity: 1; }',
    '}',
    '</style>',
    
    '<div style="margin-bottom:10px;">',
    
    '<span style="',
    'display:inline-block;',
    'width:12px;',
    'height:12px;',
    'margin:0 5px;',
    'border-radius:50%;',
    'background:#007AFF;',
    'animation:snowsoftAppleDotPulse 1.2s infinite ease-in-out;',
    'vertical-align:middle;',
    '"></span>',
    
    '<span style="',
    'display:inline-block;',
    'width:12px;',
    'height:12px;',
    'margin:0 5px;',
    'border-radius:50%;',
    'background:#34C759;',
    'animation:snowsoftAppleDotPulse 1.2s infinite ease-in-out;',
    'animation-delay:0.15s;',
    'vertical-align:middle;',
    '"></span>',
    
    '<span style="',
    'display:inline-block;',
    'width:12px;',
    'height:12px;',
    'margin:0 5px;',
    'border-radius:50%;',
    'background:#FF9500;',
    'animation:snowsoftAppleDotPulse 1.2s infinite ease-in-out;',
    'animation-delay:0.30s;',
    'vertical-align:middle;',
    '"></span>',
    
    '</div>',
    
    '<div style="font-size:12px;color:#666;">',
    message,
    '</div>',
    
    '</div>'
  )
}


# # iris example in R-----------
# library(caret)
# data(iris)
#
# #Split into train and test dataset
# trainIndex <- createDataPartition(iris$Species, p = .8,
#                                   list = FALSE,
#                                   times = 1)
# train <- iris[ trainIndex,]
# test  <- iris[-trainIndex,]
#
# fitControl <- trainControl(
#   method = "repeatedcv",
#   number = 10,
#   repeats = 5)
#
# dt.fit <- train(Species ~ ., data = train,
#                 method = "rpart",
#                 trControl = fitControl,
#                 preProcess=c("center", "scale"))
#
# predictions <- predict(dt.fit, test)
# predictions
#
# eval<- confusionMatrix(predictions, test$Species)
#


# # data cleaning---------------
#
# for(fac in facs)
#   data[[fac]]<-as.factor(data[[fac]])
#
# for(cov in covs)
#   data[[cov]] <- jmvcore::toNumeric(data[[cov]])
#
# # data[[dep]] <- jmvcore::toNumeric(data[[dep]])
#
# # When caretList() runs a tree-based model
# # (here rpart, but also applies to random forests),
# # it converts the factor levels into variables which are used to split the tree.
# # For these variables, names starting with a number are not allowed nor that they contain spaces.
# # So for each of these variables, you can convert the level names to valid labels with the following code.
#
# # The values for the response variable cannot be a number !
#
# data[[dep]] <- as.factor(data[[dep]])
#
# data <- na.omit(data)
#
#
# # To speed up the function------
#
#  formula <- as.formula(paste0(self$options$dep, " ~ ."))
#
#
# # Create Train/test dataset using caret package-----------------
#
#   set.seed(1234)
#   split1<- caret::createDataPartition(data[[dep]], p=per,list = F)
#   train1 <-data[split1,]
#   test1 <- data[-split1,]
#
# # Transformed dataset-----------------
# # Create the bagImpute model on the training data
# # for missing values with continuous variables..
#
#   preProcValues <- caret::preProcess(train1,
#                                      method = trans)
#
#   self$results$text1$setContent(preProcValues)
#
#   train <- predict(preProcValues, train1)
#   test <- predict(preProcValues, test1)
#
#
# # Dummy coding for factors vars.-------------------
#
#   if(isTRUE(self$options$facs==TRUE)){
#   #if(isTRUE(condition)==TRUE) {do something}
#
#   #if ( !is.null(self$options$facs) && self$options$facs==TRUE) {
#
#
#  # To speed up the function------
#
#     formula <- as.formula(paste0(self$options$dep, " ~ ."))
#
#   # One-Hot Encoding
#   # Creating dummy variables is converting a categorical variable to as many binary variables as here are categories.
#   dummies_model <- caret::dummyVars(formula,
#                                     data=train1)
#
#   # Create the dummy variables using predict. The Y variable (Purchase) will not be present in trainData_mat.
#   trainData_mat <- predict(dummies_model, newdata = test1)
#
#   # Convert to dataframe
#   train <- data.frame(trainData_mat)
#
#   }
#
#   # trainControl function-----------
#
#    ctrl <- caret::trainControl(method = mecon,
#                                        number =number ,
#                                        repeats = repeats,
#                                        p=per,
#                                        classProbs=T,
#                                        savePredictions = T)
#
#
# # Training dataset---------------
#
#   fit <- caret::train(formula,
#                       data=train,
#                       method = method,
#                       tuneLength = tune,
#                       trControl =  ctrl)


#  # Compare ROC curves------------------
# comp <- caret::train(formula,
#                      data=train,
#                      method = cm1,
#                      tuneLength = tune,
#                      trControl =  ctrl)
#

# Comparing ROC curves with training set-----------------

# if(self$options$plot==TRUE){
#
#  image <- self$results$plot
#  state <- list(fit,comp)
#  image$setState(state)
#
# }
# Calibration curve---------
#
# if(self$options$plot4==TRUE){
#  image4 <- self$results$plot4
#  state <- list(all$fit,all$comp)
#  image4$setState(state)
# }

# Model selection plot2----------
# if(self$options$plot2==TRUE){
#  image2 <- self$results$plot2
#  image2$setState(all$fit)
# }