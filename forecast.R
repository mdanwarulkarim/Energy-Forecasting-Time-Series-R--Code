# Florida residential electricity consumption | Md Anwarul Karim
# Run Rscript forecast.R from the extracted repository.
# Alternatively, open this script and click Source. The complete analysis runs automatically.
# Read the tables, figures, and session information in the outputs directory.
# The script needs data/florida_monthly_electricity.csv beside this script's folder.
# No computer-specific file path or Kaggle login is required for the supplied copy.
# Missing packages are installed from CRAN once; this requires internet access.
#
# DATA SOURCE
# https://www.kaggle.com/datasets/naveedtaimoor/electricity-consumption-dataset
# Original file: electricity_consumption_dataset.xlsx; state FL; 1990-2023.
# IMPORTANT UNIT CHECK: the workbook labels REC as GWh, but its numerical values
# are MWh. The supplied audited CSV divides REC by 1000 to obtain rec_gwh.
# Its 2023 annual raw sum is 135,805,021.1 MWh = 135,805.0211 GWh, consistent with
# the EIA Florida state profile's rounded residential total of 135,805 GWh.
#
# RELATED R EXAMPLES (methodological references; code below is original)
# https://www.kaggle.com/code/sarvaninandipati/us-electricity-timeseries-forecast-using-arima
# https://www.kaggle.com/code/apoorvabhide/energy-consumption-time-series-forecasting-in-r
# https://pkg.robjhyndman.com/forecast/reference/Arima.html
# https://pkg.robjhyndman.com/forecast/reference/stlm.html
# https://cran.r-project.org/web/packages/tseries/tseries.pdf
#
get_project_directory <- function() {
  # Prefer this sourced script's path over an outer Rscript driver's --file.
  # source() records the source path in a call frame.
  frames <- sys.frames()
  for (i in rev(seq_along(frames))) {
    if (!is.null(frames[[i]]$ofile)) {
      return(dirname(normalizePath(frames[[i]]$ofile, mustWork = TRUE)))
    }
  }
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- args[grepl("^--file=", args)]
  if (length(file_arg)) {
    script_path <- sub("^--file=", "", file_arg[1])
    # Rscript can encode spaces as ~+~ in --file; retain any real literal filename.
    if (!file.exists(script_path)) {
      script_path <- gsub("~+~", " ", script_path, fixed = TRUE)
    }
    return(dirname(normalizePath(script_path, mustWork = TRUE)))
  }
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    active <- rstudioapi::getActiveDocumentContext()$path
    if (nzchar(active)) return(dirname(normalizePath(active, mustWork = TRUE)))
  }
  normalizePath(getwd(), mustWork = TRUE)
}

PROJECT_DIR <- get_project_directory()
required_packages <- c("forecast", "tseries", "jsonlite")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace,
                                             logical(1), quietly = TRUE)]
if (length(missing_packages)) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}
invisible(lapply(required_packages, function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) stop("Package unavailable: ", pkg)
}))

main <- function(project_dir) {
  set.seed(5021)
  options(stringsAsFactors = FALSE, scipen = 7)
  out <- file.path(project_dir, "outputs")
  figdir <- file.path(out, "figures")
  tabdir <- file.path(out, "tables")
  dir.create(figdir, recursive = TRUE, showWarnings = FALSE)
  dir.create(tabdir, recursive = TRUE, showWarnings = FALSE)
  sink_before <- sink.number()
  sink(file.path(out, "analysis_log.txt"), split = TRUE)
  on.exit({while (sink.number() > sink_before) sink()}, add = TRUE)
  cat("DSA5021 mini project: Florida residential electricity consumption\n")
  cat("Student: Md Anwarul Karim\n")
  cat("Analysis started:", format(Sys.time(), tz = "UTC"), "UTC\n\n")

  write_table <- function(x, name) {
    utils::write.csv(x, file.path(tabdir, paste0(name, ".csv")), row.names = FALSE,
                     na = "")
  }
  figure <- function(name, expression, width = 1800, height = 1100) {
    grDevices::png(file.path(figdir, paste0(name, ".png")), width = width,
                   height = height, res = 200, type = "cairo")
    on.exit(grDevices::dev.off(), add = TRUE)
    graphics::par(mar = c(5.2, 5.8, 4.2, 1.4), las = 1,
                  mgp = c(3.8, 1.0, 0), cex.main = 0.95, cex.lab = 0.9, cex.axis = 0.85,
                  col = "black", col.axis = "black", col.lab = "black",
                  col.main = "black", col.sub = "black", family = "Times New Roman")
    force(expression)
  }
  # Readable display labels only; model keys, filenames, and results stay unchanged.
  family_labels <- c(ARIMA = "ARIMA", SARIMA = "SARIMA", STL_ARIMA = "STL with ARIMA",
                     ARIMAX = "ARIMAX", SARIMAX = "SARIMAX", Seasonal_naive = "Seasonal naive")
  display_family <- function(x) unname(family_labels[x])
  blue <- "#245B82"
  red <- "#B34238"
  green <- "#297A61"
  gold <- "#B27D24"
  pale <- "#DCEAF4"
  alpha <- 0.05
  horizon <- 12L

  # STEP 1. READ AND CHECK THE KAGGLE DATA
  # Teacher's style: data <- read.csv("filename.csv"); head(data); summary(data).
  # Why? We first confirm the dataset has meaningful monthly dates and no gaps.
  # This dataset also needs an MWh-to-GWh correction before any modelling. --------------------------------------
  data_file <- file.path(project_dir, "data", "florida_monthly_electricity.csv")
  if (!file.exists(data_file)) {
    stop("Missing data/florida_monthly_electricity.csv. Unzip the entire project ",
         "and keep its data folder beside this R script.")
  }
  dat <- utils::read.csv(data_file, check.names = FALSE)
  required_cols <- c("date", "year", "month", "state", "rec_mwh", "rec_gwh",
                     "cooling_degree_days")
  if (!all(required_cols %in% names(dat))) stop("The CSV has unexpected columns.")
  dat$date <- as.Date(dat$date)
  dat <- dat[order(dat$date), ]
  if (anyNA(dat[, required_cols])) stop("Missing values need investigation.")
  if (anyDuplicated(dat$date)) stop("Duplicate monthly dates found.")
  if (any(dat$state != "FL")) stop("This project uses Florida (FL) only.")
  expected_dates <- seq(min(dat$date), max(dat$date), by = "month")
  if (!identical(dat$date, expected_dates)) stop("Monthly observations are incomplete.")
  if (nrow(dat) != 408L || min(dat$date) != as.Date("1990-01-01") ||
      max(dat$date) != as.Date("2023-12-01")) {
    stop("This report is based on exactly January 1990-December 2023 (408 months).")
  }
  if (any(dat$rec_gwh <= 0) || any(dat$cooling_degree_days < 0)) {
    stop("Consumption must be positive and cooling degree days nonnegative.")
  }
  if (max(abs(dat$rec_gwh - dat$rec_mwh / 1000)) > 0.000001) {
    stop("The MWh-to-GWh unit conversion is inconsistent.")
  }
  # Nothing is imputed or deleted. FL was selected for its cooling-related demand,
  # before model performance was examined. CDD is a predictor, not a target proxy.
  write_table(dat, "01_analysis_data")
  missing_summary <- data.frame(variable = required_cols,
                                missing = vapply(dat[, required_cols],
                                                 function(z) sum(is.na(z)), integer(1)))
  write_table(missing_summary, "01_missing_values")

  # STEP 2. CREATE MONTHLY ts OBJECTS AND A CHRONOLOGICAL HOLDOUT
  # Teacher's style: y <- ts(values, start=c(1990,1), frequency=12).
  # For monthly data, frequency 12 means there are 12 observations each year.
  # window() creates train/test periods in time order, never at random. ----------------
  y <- stats::ts(dat$rec_gwh, start = c(1990, 1), frequency = 12)
  cdd <- stats::ts(dat$cooling_degree_days, start = c(1990, 1), frequency = 12)
  # window() retains the monthly time-series attributes; y[indices] may not.
  y_train <- stats::window(y, end = c(2022, 12))
  y_test <- stats::window(y, start = c(2023, 1))
  cdd_train <- stats::window(cdd, end = c(2022, 12))
  cdd_test <- stats::window(cdd, start = c(2023, 1))
  z_train <- log(y_train)
  z_full <- log(y)
  n_train <- length(y_train)
  dates_train <- dat$date[seq_len(n_train)]
  dates_test <- dat$date[(n_train + 1):nrow(dat)]
  dates_future <- seq(max(dat$date), by = "month", length.out = 13)[-1]
  cat("Data:", nrow(dat), "monthly observations; training:", n_train,
      "; holdout:", length(y_test), "\n")
  cat("Consumption measured in GWh; weather measured in cooling degree days.\n")

  descriptive <- data.frame(
    sample = c("Full sample", "Training", "Holdout"),
    n = c(length(y), length(y_train), length(y_test)),
    minimum_gwh = c(min(y), min(y_train), min(y_test)),
    maximum_gwh = c(max(y), max(y_train), max(y_test)),
    mean_gwh = c(mean(y), mean(y_train), mean(y_test)),
    sd_gwh = c(stats::sd(y), stats::sd(y_train), stats::sd(y_test)))
  write_table(descriptive, "02_descriptive_statistics")
  annual <- stats::aggregate(cbind(rec_gwh, cooling_degree_days) ~ year,
                             data = dat, FUN = sum)
  write_table(annual, "02_annual_totals")

  # STEP 3. PLOT TREND, SEASONALITY AND IRREGULAR MOVEMENTS
  # First view the original graph: is there growth, seasonal repetition or spikes?
  # Then use STL to separate trend, seasonality and remaining irregular movement.
  # All graphs have labels and are saved as PNG files for the Word report. ---------------------
  # The full-series plot describes the dataset. Model choice uses training only.
  figure("01_series_and_cooling", {
    graphics::par(mfrow = c(2, 1), mar = c(5.2, 5.8, 4.2, 1.4))
    plot(dat$date, dat$rec_gwh, type = "l", lwd = 1.2, col = blue,
         xlab = "", ylab = "Consumption (GWh)",
         main = "Florida residential electricity consumption")
    abline(v = as.Date("2023-01-01"), col = red, lty = 2)
    legend("topleft", legend = c("Observed", "2023 holdout begins"),
           col = c(blue, red), text.col = "black", lty = c(1, 2), bty = "n", cex = 0.8)
    plot(dat$date, dat$cooling_degree_days, type = "l", lwd = 1.1, col = green,
         xlab = "Month", ylab = "Cooling degree days",
         main = "External predictor: monthly cooling degree days")
    abline(v = as.Date("2023-01-01"), col = red, lty = 2)
  }, height = 1600)
  figure("02_monthly_seasonality", {
    boxplot(as.numeric(y_train) ~ cycle(y_train), names = month.abb,
            col = pale, border = blue, xlab = "Calendar month",
            ylab = "Consumption (GWh)",
            main = "Monthly distribution in the training data, 1990 to 2022")
  })
  monthly <- stats::aggregate(dat[seq_len(n_train), c("rec_gwh", "cooling_degree_days")],
                              by = list(month = dat$month[seq_len(n_train)]), mean)
  monthly$month_name <- month.abb[monthly$month]
  write_table(monthly, "03_training_monthly_means")
  # STL is fitted to LOG consumption because its seasonal swings change with scale.
  # s.window=13 allows the seasonal pattern to change gradually; robust=TRUE
  # reduces the influence of unusual observations without deleting them.
  stl_train <- stats::stl(z_train, s.window = 13, robust = TRUE)
  sa_train <- forecast::seasadj(stl_train)
  stl_comp <- stl_train$time.series
  seasonal_strength <- max(0, 1 - stats::var(stl_comp[, "remainder"]) /
                            stats::var(stl_comp[, "seasonal"] + stl_comp[, "remainder"]))
  trend_strength <- max(0, 1 - stats::var(stl_comp[, "remainder"]) /
                         stats::var(stl_comp[, "trend"] + stl_comp[, "remainder"]))
  figure("03_stl_training", {
    graphics::par(mfrow = c(4, 1), mar = c(2.6, 4.3, 1.9, 1.0))
    components <- list("Log consumption" = as.numeric(z_train),
                       "Trend" = stl_comp[, "trend"],
                       "Seasonal" = stl_comp[, "seasonal"],
                       "Remainder" = stl_comp[, "remainder"])
    for (nm in names(components)) {
      plot(dates_train, components[[nm]], type = "l", col = blue, lwd = 1,
           xlab = "", ylab = "", main = nm)
      if (nm %in% c("Seasonal", "Remainder")) abline(h = 0, col = "grey70", lty = 2)
    }
  }, height = 1800)
  write_table(data.frame(date = dates_train, log_consumption = as.numeric(z_train),
                         stl_comp), "03_stl_components_training")
  irregular_idx <- order(abs(stl_comp[, "remainder"]), decreasing = TRUE)[1:8]
  irregular <- data.frame(date = dates_train[irregular_idx],
                          consumption_gwh = as.numeric(y_train)[irregular_idx],
                          log_stl_remainder = stl_comp[irregular_idx, "remainder"])
  write_table(irregular, "03_largest_training_irregular_movements")

  # STEP 4. ADF AND KPSS TESTS
  # Teacher's practice: adf.test(y) and kpss.test(y).
  # ADF null hypothesis: the series contains a unit root.
  # KPSS null hypothesis: the series is stationary (under its chosen null).
  # Report the p-value and say whether H0 is rejected at the 5% level. -------------------------------------------------
  # ADF H0: a unit root. A small p-value rejects a unit root.
  # KPSS(Level) H0: level stationarity. A small p-value rejects stationarity.
  # tseries::adf.test includes an intercept and linear trend. KPSS(Trend) is also
  # reported to make this distinction explicit. These are not seasonal-root tests.
  test_one <- function(series, series_name, test_name) {
    warning_text <- character()
    value <- withCallingHandlers({
      if (test_name == "ADF") {
        tseries::adf.test(as.numeric(series), alternative = "stationary",
                          k = trunc((length(series) - 1)^(1/3)))
      } else {
        tseries::kpss.test(as.numeric(series),
                           null = if (test_name == "KPSS_Trend") "Trend" else "Level",
                           lshort = TRUE)
      }
    }, warning = function(w) {
      warning_text <<- c(warning_text, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
    p <- as.numeric(value$p.value)
    label <- format(p, digits = 5)
    if (any(grepl("smaller", warning_text, ignore.case = TRUE))) label <- paste0("< ", label)
    if (any(grepl("greater", warning_text, ignore.case = TRUE))) label <- paste0("> ", label)
    data.frame(series = series_name, test = test_name, n = length(series),
                statistic = unname(value$statistic),
                lag_or_bandwidth = if (length(value$parameter)) unname(value$parameter[1]) else NA,
                p_value = p, p_value_label = label,
                null_hypothesis = if (test_name == "ADF") "Unit root" else
                  if (test_name == "KPSS_Trend") "Trend stationarity" else "Level stationarity",
                decision_5pct = if (p < alpha) "Reject H0" else "Do not reject H0",
                warning = paste(unique(warning_text), collapse = "; "))
  }

  # STEP 5. CHOOSE DIFFERENCING USING TRAINING DATA ONLY
  # Teacher's practice: plot(diff(y)); inspect ADF and KPSS again.
  # Seasonal differencing for monthly data is diff(y, lag=12).
  # If this is enough, do not automatically apply another ordinary difference. -----------------------
  # Seasonal strength supports differencing for forecasting. OCSB is also
  # reported as a sensitivity check; its unit-root null is a different question.
  # Here strong annual dependence and the stationary seasonal difference justify
  # the seasonal-strength choice, even when OCSB suggests D=0.
  D_ocsb <- forecast::nsdiffs(z_train, test = "ocsb", max.D = 1)
  D <- forecast::nsdiffs(z_train, test = "seas", max.D = 1)
  z_seasonal <- if (D > 0) diff(z_train, lag = 12, differences = D) else z_train
  d <- forecast::ndiffs(z_seasonal, test = "kpss", alpha = alpha, max.d = 2)
  stationary_train <- if (d > 0) diff(z_seasonal, differences = d) else z_seasonal
  d_plain <- forecast::ndiffs(z_train, test = "kpss", alpha = alpha, max.d = 2)
  d_sa <- forecast::ndiffs(sa_train, test = "kpss", alpha = alpha, max.d = 2)
  d_adf_after_seasonal <- forecast::ndiffs(z_seasonal, test = "adf", alpha = alpha, max.d = 2)
  # Do not automatically force both d=1 and D=1: this can overdifference the data.
  cat("Chosen differencing: SARIMA d=", d, ", D=", D,
      "; plain ARIMA d=", d_plain, "; STL-adjusted ARIMA d=", d_sa, "\n", sep = "")
  test_series <- list(raw_training = y_train, log_training = z_train,
                      log_ordinary_difference = diff(z_train),
                      log_seasonal_difference = diff(z_train, lag = 12),
                      log_both_differences = diff(diff(z_train, lag = 12)),
                      log_selected_stationary = stationary_train,
                      stl_adjusted_log_training = sa_train,
                      cdd_training = cdd_train)
  stationarity <- do.call(rbind, lapply(names(test_series), function(nm) {
    do.call(rbind, lapply(c("ADF", "KPSS_Level", "KPSS_Trend"), function(tt) {
      test_one(test_series[[nm]], nm, tt)
    }))
  }))
  write_table(stationarity, "04_stationarity_tests")
  print(stationarity[, c("series", "test", "statistic", "p_value_label", "decision_5pct")],
        row.names = FALSE)
  differencing <- data.frame(
    component = c("Seasonal D (seasonal-strength rule)", "Seasonal D (OCSB sensitivity)",
                  "Ordinary d after seasonal difference (KPSS)",
                  "Ordinary d after seasonal difference (ADF check)",
                  "Plain ARIMA d (KPSS)", "STL-adjusted ARIMA d (KPSS)"),
    selected_value = c(D, D_ocsb, d, d_adf_after_seasonal, d_plain, d_sa))
  write_table(differencing, "05_differencing_decisions")
  figure("04_differenced_training_series", {
    graphics::par(mfrow = c(3, 1), mar = c(5.0, 5.6, 4.2, 1.4))
    plot(z_train, col = blue, xlab = "Year", ylab = "Log GWh", main = "Training log consumption")
    plot(diff(z_train, lag = 12), col = blue, xlab = "Year", ylab = "Change",
         main = "Seasonal difference of log consumption")
    plot(stationary_train, col = green, xlab = "Year", ylab = "Transformed value",
         main = paste0("Selected stationary transformation: d = ", d, ", D = ", D))
    abline(h = 0, col = "grey70", lty = 2)
  }, height = 1800)

  # STEP 6. ACF AND PACF
  # Teacher's practice: acf(series) and pacf(series).
  # ACF shows correlations between observations separated by each lag.
  # PACF helps identify the direct relationship at a lag after earlier lags.
  # Examine lags 1, 2 and 12 before suggesting candidate orders. -------------------------------------------------------
  # Numeric input keeps horizontal axes in MONTHS, avoiding fractional-year labels.
  figure("05_acf_pacf_training", {
    graphics::par(mfrow = c(2, 2), mar = c(5.2, 5.6, 4.5, 1.4))
    acf(as.numeric(z_train), lag.max = 36, main = "ACF: training log series", xlab = "Lag (months)")
    pacf(as.numeric(z_train), lag.max = 36, main = "PACF: training log series", xlab = "Lag (months)")
    acf(as.numeric(stationary_train), lag.max = 36, main = "ACF: chosen stationary series", xlab = "Lag (months)")
    pacf(as.numeric(stationary_train), lag.max = 36, main = "PACF: chosen stationary series", xlab = "Lag (months)")
  }, height = 1600)
  correlations <- function(s, name) {
    a <- as.numeric(acf(as.numeric(s), lag.max = 36, plot = FALSE)$acf)[-1]
    p <- as.numeric(pacf(as.numeric(s), lag.max = 36, plot = FALSE)$acf)
    bound <- stats::qnorm(0.975) / sqrt(length(s))
    data.frame(series = name, lag_months = seq_along(a), acf = a, pacf = p,
                approximate_95pct_bound = bound,
                acf_outside_bound = abs(a) > bound, pacf_outside_bound = abs(p) > bound)
  }
  acf_table <- rbind(correlations(z_train, "Training log series"),
                     correlations(stationary_train, "Chosen stationary series"))
  write_table(acf_table, "06_acf_pacf_values")
  print(acf_table[acf_table$series == "Chosen stationary series" &
                    acf_table$lag_months %in% c(1:6, 12, 24, 36), ], row.names = FALSE)

  # STEP 7. DEFINE A SMALL, EXPLICIT CANDIDATE UNIVERSE
  # The project asks us to fit ALL combinations of the suggested orders.
  # Use p and q = 0, 1, 2 and seasonal P and Q = 0, 1.
  # Avoid unlimited searching; list exactly which combinations are compared. -------------------------
  # The stationary ACF has its strongest short-lag signal at lag 1; the PACF
  # also emphasizes lag 1. Orders 0:2 cover parsimonious neighboring alternatives.
  # P,Q=0:1 allow the substantial annual AR/MA dependence at lag 12.
  # The exact p/q grid is printed and every combination is fitted below.
  # 'All combinations' means all combinations in this declared finite universe.
  p_values <- 0:2
  q_values <- 0:2
  seasonal_values <- 0:1
  # Fixed policy: estimate a mean only when d+D=0; use no drift in integrated
  # models. This avoids imposing a persistent deterministic growth rate and
  # keeps the constant specification consistent within each candidate grid.

  model_order_text <- function(p, d, q, P = 0, D = 0, Q = 0, seasonal = FALSE) {
    first <- sprintf("ARIMA(%d,%d,%d)", p, d, q)
    if (seasonal) paste0(first, sprintf("(%d,%d,%d)[12]", P, D, Q)) else first
  }
  residual_stats <- function(fit, family, stage = "Training") {
    o <- forecast::arimaorder(fit)
    p <- as.integer(o["p"]); dd <- as.integer(o["d"]); q <- as.integer(o["q"])
    P <- if ("P" %in% names(o)) as.integer(o["P"]) else 0L
    DD <- if ("D" %in% names(o)) as.integer(o["D"]) else 0L
    Q <- if ("Q" %in% names(o)) as.integer(o["Q"]) else 0L
    e <- as.numeric(stats::residuals(fit))
    # Remove observations affected most directly by differencing initialization.
    burn <- max(1L, dd + 12L * DD)
    if (length(e) > burn) e <- e[-seq_len(burn)]
    e <- e[is.finite(e)]
    fitdf <- p + q + P + Q
    test_lag <- max(24L, fitdf + 3L)
    lb <- stats::Box.test(e, lag = test_lag, type = "Ljung-Box", fitdf = fitdf)
    # Compute the upper-tail probability directly: 1-pchisq() can round to zero.
    lb_p <- stats::pchisq(unname(lb$statistic), df = unname(lb$parameter), lower.tail = FALSE)
    data.frame(family = family, stage = stage, residual_n = length(e),
                initial_values_removed = burn, residual_mean = mean(e),
                residual_sd = stats::sd(e), ljung_box_lag = test_lag,
                model_df = fitdf, ljung_box_statistic = unname(lb$statistic),
                ljung_box_p_value = lb_p,
                no_autocorrelation_detected_5pct = lb_p >= alpha)
  }

  covariance_check <- function(fit) {
    v <- fit$var.coef
    if (!length(stats::coef(fit))) return(list(valid = TRUE, minimum_eigenvalue = NA_real_))
    if (is.null(v) || !is.matrix(v) || any(!is.finite(v))) {
      return(list(valid = FALSE, minimum_eigenvalue = NA_real_))
    }
    eigenvalues <- eigen((v + t(v)) / 2, symmetric = TRUE, only.values = TRUE)$values
    tolerance <- max(1, max(abs(eigenvalues))) * 1e-12
    list(valid = all(diag(v) > 0) && min(eigenvalues) > tolerance,
          minimum_eigenvalue = min(eigenvalues))
  }

  # STEPS 8-9. FIT EVERY COMBINATION AND COMPARE AIC/BIC
  # Teacher's practice: fit <- Arima(y, order=c(p,d,q)); summary(fit).
  # Smaller AIC or BIC is preferred among comparable models.
  # We record unsuccessful fits instead of hiding them, and we check residuals
  # before treating the model with the lowest BIC as adequate. -----------------------
  grid_fit <- function(series, dd, DD, family, seasonal, xreg = NULL) {
    g <- expand.grid(p = p_values, q = q_values,
                     P = if (seasonal) seasonal_values else 0,
                     Q = if (seasonal) seasonal_values else 0,
                     KEEP.OUT.ATTRS = FALSE)
    g$d <- dd; g$D <- DD
    g$family <- family
    g$model <- mapply(model_order_text, g$p, g$d, g$q, g$P, g$D, g$Q,
                      MoreArgs = list(seasonal = seasonal))
    g$include_mean <- dd + DD == 0
    g$include_drift <- FALSE
    g$AIC <- g$AICc <- g$BIC <- g$log_likelihood <- g$ljung_box_p <- NA_real_
    g$convergence_code <- NA_integer_
    g$covariance_positive_definite <- NA
    g$covariance_minimum_eigenvalue <- NA_real_
    g$status <- "not_fitted"
    g$warnings <- ""
    fits <- vector("list", nrow(g))
    cat("\nFitting", nrow(g), "candidate models for", family, "...\n")
    for (i in seq_len(nrow(g))) {
      warning_text <- character()
      fit <- tryCatch(withCallingHandlers(
        forecast::Arima(series, order = c(g$p[i], dd, g$q[i]),
                         seasonal = list(order = c(g$P[i], DD, g$Q[i]), period = 12),
                         xreg = xreg, include.mean = dd + DD == 0,
                         include.drift = FALSE, method = "ML",
                         optim.control = list(maxit = 1000)),
        warning = function(w) {
          warning_text <<- c(warning_text, conditionMessage(w))
          invokeRestart("muffleWarning")
        }), error = function(e) e)
      g$warnings[i] <- paste(unique(warning_text), collapse = "; ")
      if (inherits(fit, "error")) {
        g$status[i] <- paste("error:", conditionMessage(fit))
      } else {
        g$convergence_code[i] <- if (is.null(fit$code)) 0L else fit$code
        g$AIC[i] <- fit$aic; g$AICc[i] <- fit$aicc; g$BIC[i] <- fit$bic
        g$log_likelihood[i] <- as.numeric(stats::logLik(fit))
        cv <- covariance_check(fit)
        g$covariance_positive_definite[i] <- cv$valid
        g$covariance_minimum_eigenvalue[i] <- cv$minimum_eigenvalue
        valid <- cv$valid && g$convergence_code[i] == 0L && is.finite(fit$bic) &&
          all(is.finite(stats::coef(fit))) && is.finite(fit$sigma2) && fit$sigma2 > 0
        if (valid) {
          g$status[i] <- "converged"
          # Store numeric regressors in the call so predict.Arima does not try
          # to find a vanished local variable after this helper returns.
          fit$call$xreg <- xreg
          fits[[i]] <- fit
          g$ljung_box_p[i] <- residual_stats(fit, family)$ljung_box_p_value
        } else {
          g$status[i] <- if (!cv$valid) "excluded: invalid coefficient covariance" else
            "excluded: nonconverged or invalid fit"
        }
      }
      if (i %% 8L == 0L || i == nrow(g)) {
        cat("  ", family, ": ", i, "/", nrow(g), " complete\n", sep = "")
        flush.console()
      }
    }
    usable <- which(g$status == "converged")
    if (!length(usable)) stop("No usable candidate models for ", family)
    bic_order <- usable[order(g$BIC[usable])]
    aic_best <- usable[which.min(g$AIC[usable])]
    bic_best <- bic_order[1]
    adequate <- bic_order[g$ljung_box_p[bic_order] >= alpha]
    # Training-only adequacy screening: choose minimum BIC among candidates
    # passing the stated residual check. Retain the BIC winner if none pass and
    # honestly report the remaining autocorrelation. Holdout scores never enter.
    chosen <- if (length(adequate)) adequate[1] else bic_best
    reason <- if (chosen == bic_best && length(adequate)) {
      "Minimum BIC; no residual autocorrelation detected at lag 24"
    } else if (length(adequate)) {
      "Lowest BIC among candidates passing the training residual check"
    } else {
      "Minimum BIC; no candidate passes the training residual check"
    }
    g$AIC_winner <- seq_len(nrow(g)) == aic_best
    g$BIC_winner <- seq_len(nrow(g)) == bic_best
    g$selected <- seq_len(nrow(g)) == chosen
    write_table(g[order(g$BIC, na.last = TRUE), ], paste0("08_grid_", family))
    cat("Selected", family, ":", g$model[chosen], "; AIC =", round(g$AIC[chosen], 3),
        "; BIC =", round(g$BIC[chosen], 3), "; Ljung-Box p =",
        signif(g$ljung_box_p[chosen], 4), "\n")
    list(fit = fits[[chosen]], grid = g, row = g[chosen, ],
          aic_winner = g[aic_best, ], bic_winner = g[bic_best, ], reason = reason,
          order = c(g$p[chosen], dd, g$q[chosen]),
          seasonal_order = c(g$P[chosen], DD, g$Q[chosen]))
  }

  # CDD/100 keeps the regression coefficient easy to interpret: a 100-degree-day
  # change. The scale is a fixed physical conversion, not estimated from holdout.
  x_train <- matrix(as.numeric(cdd_train) / 100, ncol = 1,
                     dimnames = list(NULL, "CDD_per_100"))
  fits_train <- list()
  fits_train$ARIMA <- grid_fit(z_train, d_plain, 0, "ARIMA", seasonal = FALSE)
  fits_train$SARIMA <- grid_fit(z_train, d, D, "SARIMA", seasonal = TRUE)
  fits_train$STL_ARIMA <- grid_fit(sa_train, d_sa, 0, "STL_ARIMA", seasonal = FALSE)
  fits_train$ARIMAX <- grid_fit(z_train, d_plain, 0, "ARIMAX", seasonal = FALSE,
                                xreg = x_train)
  fits_train$SARIMAX <- grid_fit(z_train, d, D, "SARIMAX", seasonal = TRUE,
                                 xreg = x_train)
  all_grids <- do.call(rbind, lapply(fits_train, function(z) z$grid))
  write_table(all_grids, "08_all_candidate_models")
  selected_rows <- do.call(rbind, lapply(names(fits_train), function(nm) {
    z <- fits_train[[nm]]
    data.frame(family = nm, model = z$row$model, AIC = z$row$AIC, BIC = z$row$BIC,
               AICc = z$row$AICc, AIC_winner_model = z$aic_winner$model,
               BIC_winner_model = z$bic_winner$model,
               AIC_minimum = z$aic_winner$AIC, BIC_minimum = z$bic_winner$BIC,
               selected_ljung_box_p = z$row$ljung_box_p,
               selection_reason = z$reason,
               p = z$order[1], d = z$order[2], q = z$order[3],
               P = z$seasonal_order[1], D = z$seasonal_order[2], Q = z$seasonal_order[3])
  }))
  write_table(selected_rows, "09_selected_models")

  # STEPS 10-11. RESIDUAL PLOTS, ACF AND ADEQUACY
  # Teacher's practice: checkresiduals(fit), acf(residuals(fit)), Box.test().
  # H0 for Ljung-Box: no serial correlation through the tested lag.
  # A p-value above 0.05 means no significant autocorrelation was detected;
  # it is NOT absolute proof that the model assumptions are satisfied. ------------------------------
  diagnostic_plot <- function(fit, family, stage) {
    e <- stats::residuals(fit)
    s <- residual_stats(fit, family, stage)
    n_burn <- s$initial_values_removed
    ev <- as.numeric(e)[-(seq_len(n_burn))]
    tv <- as.numeric(time(e))[-seq_len(n_burn)]
    keep <- is.finite(ev)
    ev <- ev[keep]; tv <- tv[keep]
    figure(paste0("06_residuals_", family, "_", tolower(stage)), {
      graphics::par(mfrow = c(2, 2), mar = c(5.2, 5.6, 4.5, 1.4))
      plot(tv, ev, type = "l", col = blue, xlab = "Year", ylab = "Log innovation",
           main = paste(display_family(family), "residuals"))
      abline(h = 0, col = "grey60", lty = 2)
      acf(ev, lag.max = 36, main = "Residual ACF", xlab = "Lag (months)")
      hist(ev, breaks = "FD", col = pale, border = "white", xlab = "Log innovation",
           main = "Residual distribution")
      qqnorm(ev, pch = 16, cex = 0.45, col = blue, main = "Normal quantile plot")
      qqline(ev, col = red, lwd = 1.4)
    }, height = 1600)
    s
  }
  diagnostics_train <- do.call(rbind, lapply(names(fits_train), function(nm) {
    diagnostic_plot(fits_train[[nm]]$fit, nm, "Training")
  }))
  write_table(diagnostics_train, "10_residual_diagnostics_training")
  print(diagnostics_train, row.names = FALSE)

  coefficients_table <- function(fit, family, stage) {
    b <- stats::coef(fit)
    v <- diag(fit$var.coef)
    se <- rep(NA_real_, length(v))
    valid_variance <- is.finite(v) & v > 0
    se[valid_variance] <- sqrt(v[valid_variance])
    # Invalid estimated variance is unavailable, never a zero standard error.
    data.frame(family = family, stage = stage, coefficient = names(b), estimate = unname(b),
                standard_error = unname(se), approximate_z = unname(b / se),
                approximate_p = unname(2 * stats::pnorm(-abs(b / se))),
                covariance_positive_definite = covariance_check(fit)$valid)
  }
  coef_train <- do.call(rbind, lapply(names(fits_train), function(nm) {
    coefficients_table(fits_train[[nm]]$fit, nm, "Training")
  }))
  write_table(coef_train, "09_coefficients_training")

  # STEP 12. FORECASTING: A FAIR HISTORICAL CHECK AND A FINAL 12-MONTH HORIZON
  # Teacher's practice: fc <- forecast(fit, h=12); plot(fc).
  # ARIMAX/SARIMAX also need xreg values for the future 12 months.
  # Future CDD is not known in advance, so we forecast weather first.
  # The teacher's half-hourly demonstration provides actual test xreg values;
  # we deliberately avoid that look-ahead when judging year-ahead accuracy. --
  # Future weather is unknown. Forecast CDD with a model fitted to TRAINING CDD,
  # never use actual 2023 CDD as if it were available in December 2022.
  weather_train <- forecast::auto.arima(cdd_train, seasonal = TRUE, stepwise = TRUE,
                                         approximation = FALSE, max.p = 3, max.q = 3,
                                         max.P = 1, max.Q = 1, max.d = 1, max.D = 1,
                                         allowdrift = FALSE, ic = "bic")
  weather_holdout_fc <- forecast::forecast(weather_train, h = horizon, level = 95)
  cdd_holdout_predicted <- pmax(0, as.numeric(weather_holdout_fc$mean))
  x_holdout_predicted <- matrix(cdd_holdout_predicted / 100, ncol = 1,
                                 dimnames = list(NULL, "CDD_per_100"))
  weather_model_order <- forecast::arimaorder(weather_train)
  cat("\nWeather forecasting order (training only):\n")
  print(weather_model_order)
  cat("Negative CDD point forecasts clipped to zero:",
      sum(as.numeric(weather_holdout_fc$mean) < 0), "\n")

  # Convert log forecasts to original-scale MEANS, not unadjusted medians.
  # For a normal log forecast Z~N(mu,v), E(exp(Z))=exp(mu+v/2).
  # Interval endpoints are exponentiated without this mean correction.
  backtransform <- function(fc, dates, family, seasonal_addition = NULL,
                            interval_note = "Lognormal prediction interval") {
    mu <- as.numeric(fc$mean)
    lower_log <- as.numeric(fc$lower[, 1])
    upper_log <- as.numeric(fc$upper[, 1])
    variance <- ((upper_log - lower_log) / (2 * stats::qnorm(0.975)))^2
    if (!is.null(seasonal_addition)) {
      mu <- mu + seasonal_addition
      lower_log <- lower_log + seasonal_addition
      upper_log <- upper_log + seasonal_addition
    }
    data.frame(date = dates, family = family,
                mean_gwh = exp(mu + variance / 2),
                median_gwh = exp(mu), lower_95_gwh = exp(lower_log),
                upper_95_gwh = exp(upper_log), forecast_log_variance = variance,
                interval_interpretation = interval_note)
  }
  stl_season_forecast <- function(stl_object) {
    # The forecast starts with the month after the last observation. As the
    # sample ends in December, tail(...,12) is ordered January through December.
    rep(tail(stl_object$time.series[, "seasonal"], 12), length.out = horizon)
  }
  forecasts_from_models <- function(models, stl_object, y_history, xfuture, dates) {
    rows <- lapply(names(models), function(nm) {
      fit <- models[[nm]]
      fc <- if (nm %in% c("ARIMAX", "SARIMAX")) {
        forecast::forecast(fit, xreg = xfuture, h = horizon, level = 95)
      } else {
        forecast::forecast(fit, h = horizon, level = 95)
      }
      seas <- if (nm == "STL_ARIMA") stl_season_forecast(stl_object) else NULL
      note <- if (nm %in% c("ARIMAX", "SARIMAX")) {
        "95% conditional prediction interval; future CDD uncertainty omitted"
      } else if (nm == "STL_ARIMA") {
        "95% prediction interval conditional on estimated/repeated STL seasonality"
      } else "95% model-based prediction interval"
      backtransform(fc, dates, nm, seas, note)
    })
    # Seasonal naive is intentionally on the observed GWh scale.
    naive <- forecast::snaive(y_history, h = horizon, level = 95)
    rows[[length(rows) + 1L]] <- data.frame(
      date = dates, family = "Seasonal_naive", mean_gwh = as.numeric(naive$mean),
      median_gwh = as.numeric(naive$mean), lower_95_gwh = as.numeric(naive$lower[, 1]),
      upper_95_gwh = as.numeric(naive$upper[, 1]), forecast_log_variance = NA_real_,
      interval_interpretation = "95% seasonal-naive prediction interval on GWh scale")
    do.call(rbind, rows)
  }
  training_models <- lapply(fits_train, function(z) z$fit)
  holdout_forecasts <- forecasts_from_models(training_models, stl_train, y_train,
                                               x_holdout_predicted, dates_test)
  holdout_forecasts$actual_gwh <- rep(as.numeric(y_test), times = length(unique(holdout_forecasts$family)))
  write_table(holdout_forecasts, "12_holdout_forecasts_2023")
  weather_holdout <- data.frame(date = dates_test, predicted_cdd = cdd_holdout_predicted,
                                 actual_cdd = as.numeric(cdd_test),
                                 prediction_error = as.numeric(cdd_test) - cdd_holdout_predicted)
  write_table(weather_holdout, "12_weather_holdout_forecasts")

  # STEP 13. COMPARE FORECAST ACCURACY ON THE SAME 12 OBSERVATIONS
  # Teacher's practice: accuracy(forecast, test) and compare RMSE, MAE, MAPE.
  # Smaller RMSE means smaller typical squared-error penalty, in GWh units.
  # Compare every model on the SAME test year for a fair conclusion. --------------
  # The MASE denominator uses seasonal naive TRAINING errors only.
  mase_scale <- mean(abs(diff(as.numeric(y_train), lag = 12)))
  scores <- do.call(rbind, lapply(unique(holdout_forecasts$family), function(nm) {
    f <- holdout_forecasts[holdout_forecasts$family == nm, ]
    e <- f$actual_gwh - f$mean_gwh
    data.frame(family = nm, n = nrow(f), RMSE_GWh = sqrt(mean(e^2)),
                MAE_GWh = mean(abs(e)), MAPE_percent = 100 * mean(abs(e / f$actual_gwh)),
                MASE = mean(abs(e)) / mase_scale, mean_error_GWh = mean(e),
                coverage_95_percent = 100 * mean(f$actual_gwh >= f$lower_95_gwh &
                                                  f$actual_gwh <= f$upper_95_gwh),
                mean_interval_width_GWh = mean(f$upper_95_gwh - f$lower_95_gwh))
  }))
  scores <- scores[order(scores$RMSE_GWh), ]
  rownames(scores) <- NULL
  winner <- scores$family[1]
  write_table(scores, "13_holdout_accuracy")
  cat("\nHOLDOUT ACCURACY: JANUARY-DECEMBER 2023\n")
  print(scores, row.names = FALSE)
  cat("Lowest observed holdout RMSE:", winner, "\n")
  # This one-year ranking is descriptive, not proof that one method always wins.
  # Model structures were already selected using training criteria/diagnostics.

  family_colours <- c(ARIMA = "#7C6AA0", SARIMA = blue, STL_ARIMA = green,
                      ARIMAX = gold, SARIMAX = red, Seasonal_naive = "#6B7178")
  figure("07_holdout_forecast_comparison", {
    rng <- range(holdout_forecasts$mean_gwh, y_test)
    plot(dates_test, as.numeric(y_test), type = "o", pch = 16, col = "black", lwd = 2.2,
         ylim = rng, xlab = "Month in 2023", ylab = "Consumption (GWh)",
         main = "Holdout forecasts for January to December 2023")
    for (nm in names(family_colours)) {
      f <- holdout_forecasts[holdout_forecasts$family == nm, ]
      lines(f$date, f$mean_gwh, col = family_colours[nm], lwd = 1.5,
            lty = if (nm == "Seasonal_naive") 3 else 1)
    }
    legend("topleft", legend = c("Actual", display_family(names(family_colours))),
           col = c("black", family_colours), text.col = "black", lty = c(1, 1, 1, 1, 1, 1, 3),
           lwd = c(2.2, rep(1.5, 6)), bty = "n", cex = 0.65, ncol = 2)
  })
  figure("08_holdout_accuracy", {
    graphics::par(mar = c(4.8, 5.8, 4.2, 1.4))
    bars <- barplot(scores$RMSE_GWh, names.arg = display_family(scores$family),
                    las = 1, cex.names = 0.85,
                    col = unname(family_colours[scores$family]), border = NA,
                    ylim = c(0, max(scores$RMSE_GWh) * 1.16),
                    ylab = "Holdout RMSE (GWh)", main = "Forecast accuracy on the same 12 months")
    text(bars, scores$RMSE_GWh, labels = round(scores$RMSE_GWh, 1), pos = 3, cex = 0.8)
  })

  # REFIT FIXED MODEL STRUCTURES ON ALL OBSERVATIONS ---------------------------
  # Arima(..., model=old_fit) would keep old coefficients; we deliberately fit
  # the chosen orders again to estimate new coefficients from all 408 months.
  stl_full <- stats::stl(z_full, s.window = 13, robust = TRUE)
  sa_full <- forecast::seasadj(stl_full)
  x_full <- matrix(as.numeric(cdd) / 100, ncol = 1,
                    dimnames = list(NULL, "CDD_per_100"))
  full_models <- lapply(names(fits_train), function(nm) {
    spec <- fits_train[[nm]]
    response <- if (nm == "STL_ARIMA") sa_full else z_full
    xx <- if (nm %in% c("ARIMAX", "SARIMAX")) x_full else NULL
    fit <- forecast::Arima(response, order = spec$order,
                           seasonal = list(order = spec$seasonal_order, period = 12),
                           xreg = xx, include.mean = sum(spec$order[2], spec$seasonal_order[2]) == 0,
                           include.drift = FALSE, method = "ML",
                           optim.control = list(maxit = 1000))
    if (!is.null(fit$code) && fit$code != 0) stop("Final refit did not converge for ", nm)
    if (!covariance_check(fit)$valid) stop("Invalid covariance in final refit for ", nm)
    fit$call$xreg <- xx
    fit
  })
  names(full_models) <- names(fits_train)
  # Refit the chosen weather order too; do not use unknown future weather.
  wo <- weather_model_order
  weather_full <- forecast::Arima(
    cdd, order = unname(wo[c("p", "d", "q")]),
    seasonal = list(order = if (all(c("P", "D", "Q") %in% names(wo)))
      unname(wo[c("P", "D", "Q")]) else c(0, 0, 0), period = 12),
    include.mean = "intercept" %in% names(stats::coef(weather_train)),
    include.drift = FALSE, method = "ML")
  if ((!is.null(weather_full$code) && weather_full$code != 0L) ||
      !covariance_check(weather_full)$valid || !is.finite(weather_full$sigma2) ||
      any(!is.finite(stats::coef(weather_full)))) stop("Invalid final weather-model refit.")
  weather_future_fc <- forecast::forecast(weather_full, h = horizon, level = 95)
  if (any(!is.finite(weather_future_fc$mean))) stop("Nonfinite future weather forecast.")
  cdd_future_predicted <- pmax(0, as.numeric(weather_future_fc$mean))
  x_future <- matrix(cdd_future_predicted / 100, ncol = 1,
                      dimnames = list(NULL, "CDD_per_100"))
  final_forecasts <- forecasts_from_models(full_models, stl_full, y, x_future, dates_future)
  write_table(final_forecasts, "12_future_forecasts_2024_all_models")
  winner_forecasts <- final_forecasts[final_forecasts$family == winner, ]
  write_table(winner_forecasts, "12_future_forecasts_2024_selected")
  write_table(data.frame(date = dates_future, predicted_cdd = cdd_future_predicted),
               "12_future_weather_2024")
  diagnostics_full <- do.call(rbind, lapply(names(full_models), function(nm) {
    diagnostic_plot(full_models[[nm]], nm, "Full")
  }))
  write_table(diagnostics_full, "10_residual_diagnostics_full_refit")
  coef_full <- do.call(rbind, lapply(names(full_models), function(nm) {
    coefficients_table(full_models[[nm]], nm, "Full")
  }))
  write_table(coef_full, "09_coefficients_full_refit")

  plot_prediction <- function(f, name) {
    history_idx <- (nrow(dat) - 35):nrow(dat)
    xx <- c(dat$date[history_idx], f$date)
    yrange <- range(dat$rec_gwh[history_idx], f$lower_95_gwh, f$upper_95_gwh)
    figure(paste0("09_future_", name), {
      plot(xx, rep(NA_real_, length(xx)), type = "n", ylim = yrange,
           xlab = "Month", ylab = "Consumption (GWh)",
           main = paste(display_family(name), "forecast for 2024"))
      polygon(c(f$date, rev(f$date)), c(f$lower_95_gwh, rev(f$upper_95_gwh)),
               col = pale, border = NA)
      lines(dat$date[history_idx], dat$rec_gwh[history_idx], col = "#3B4046", lwd = 1.6)
      lines(f$date, f$mean_gwh, col = family_colours[name], lwd = 2)
      points(f$date, f$mean_gwh, col = family_colours[name], pch = 16, cex = 0.45)
      abline(v = as.Date("2024-01-01"), lty = 2, col = "grey65")
      legend("topleft", legend = c("Observed", "Forecast mean", "95% prediction interval"),
             col = c("#3B4046", family_colours[name], pale), text.col = "black", lty = c(1, 1, NA),
             pch = c(NA, NA, 15), lwd = c(1.6, 2, NA), bty = "n", cex = 0.8)
    })
  }
  for (nm in unique(final_forecasts$family)) {
    plot_prediction(final_forecasts[final_forecasts$family == nm, ], nm)
  }
  figure("10_weather_forecasts", {
    plot(dates_test, as.numeric(cdd_test), type = "o", pch = 16, col = "black", lwd = 1.7,
         ylim = range(cdd_test, cdd_holdout_predicted),
         xlab = "Month in 2023", ylab = "Cooling degree days",
         main = "Weather forecast used by ARIMAX/SARIMAX in the holdout")
    lines(dates_test, cdd_holdout_predicted, col = green, lwd = 1.7)
    legend("topleft", legend = c("Actual 2023 CDD", "CDD forecast using 1990 to 2022 only"),
           col = c("black", green), text.col = "black", lty = 1, bty = "n", cex = 0.8)
  })
  # A focused held-out interval plot allows observed interval misses to be seen.
  wh <- holdout_forecasts[holdout_forecasts$family == winner, ]
  figure("11_selected_holdout_intervals", {
    plot(wh$date, wh$mean_gwh, type = "n", ylim = range(wh$lower_95_gwh,
      wh$upper_95_gwh, wh$actual_gwh), xlab = "Month in 2023", ylab = "Consumption (GWh)",
       main = paste(display_family(winner), "holdout predictions and 95% intervals"))
    polygon(c(wh$date, rev(wh$date)), c(wh$lower_95_gwh, rev(wh$upper_95_gwh)),
             col = pale, border = NA)
    lines(wh$date, wh$mean_gwh, col = family_colours[winner], lwd = 2)
    lines(wh$date, wh$actual_gwh, col = "black", lwd = 1.7, type = "o", pch = 16)
    legend("topleft", legend = c("Actual", "Forecast mean", "95% prediction interval"),
           col = c("black", family_colours[winner], pale), text.col = "black", lty = c(1, 1, NA),
           pch = c(16, NA, 15), bty = "n", cex = 0.8)
  })

  # SAVE MACHINE-READABLE RESULTS FOR THE ACCOMPANYING WORD REPORT ------------
  summary <- list(
    project_title = "Forecasting Florida Residential Electricity Consumption with Cooling Demand",
    student_name = "Md Anwarul Karim",
    teacher_name = "Prof. Md. Moyazzem Hossain, PhD", course_code = "DSA5021",
    course_name = "Time Series Analysis and Forecasting",
    dataset_url = "https://www.kaggle.com/datasets/naveedtaimoor/electricity-consumption-dataset",
    state = "Florida (FL)", date_start = as.character(min(dat$date)),
    date_end = as.character(max(dat$date)), n_total = nrow(dat), n_training = n_train,
    n_holdout = length(y_test), train_end = "2022-12-01", holdout_start = "2023-01-01",
    forecast_origin = "2023-12-01", forecast_start = "2024-01-01", forecast_end = "2024-12-01",
    target = "Residential electricity consumption", target_unit = "GWh",
    predictor = "Cooling degree days / 100", target_transformation = "Natural logarithm",
    missing_values = sum(missing_summary$missing), missing_months = 0, duplicate_months = 0,
    unit_note = "Workbook REC numerical values are MWh despite GWh column label; divide by 1000.",
    descriptive_statistics = descriptive, annual_totals = annual,
    monthly_training_means = monthly, irregular_training_movements = irregular,
    stl_seasonal_window = 13, stl_robust = TRUE,
    seasonal_strength = seasonal_strength, trend_strength = trend_strength,
    differencing = differencing, d_sarima = d, D_sarima = D, d_arima = d_plain,
    d_stl = d_sa, D_ocsb_sensitivity = D_ocsb, stationarity_tests = stationarity, acf_pacf = acf_table,
    grid_p = p_values, grid_q = q_values, grid_P = seasonal_values, grid_Q = seasonal_values,
    grid_total = nrow(all_grids), grid_converged = sum(all_grids$status == "converged"),
    grid_failed = sum(all_grids$status != "converged"),
    grid_invalid_covariance = sum(all_grids$covariance_positive_definite == FALSE, na.rm = TRUE),
    grid_constant_policy = "Mean for d+D=0; no drift for integrated models",
    selected_models = selected_rows, coefficients_training = coef_train,
    coefficients_full = coef_full, diagnostics_training = diagnostics_train,
    diagnostics_full = diagnostics_full, holdout_accuracy = scores,
    selected_forecast_family = winner, holdout_forecasts = holdout_forecasts,
    final_forecasts = final_forecasts, selected_final_forecasts = winner_forecasts,
    weather_model_order = as.list(weather_model_order),
    weather_holdout = weather_holdout,
    weather_holdout_RMSE_CDD = sqrt(mean((as.numeric(cdd_test) - cdd_holdout_predicted)^2)),
    weather_future = data.frame(date = dates_future, predicted_cdd = cdd_future_predicted),
    weather_clipped_holdout = sum(as.numeric(weather_holdout_fc$mean) < 0),
    weather_clipped_future = sum(as.numeric(weather_future_fc$mean) < 0),
    interval_notes = c(
      "Intervals describe future observations, so prediction interval is the correct term.",
      "ARIMAX/SARIMAX intervals condition on the predicted CDD path and omit CDD forecast uncertainty.",
      "STL intervals condition on estimated/repeated seasonality and omit seasonal uncertainty.",
      "Standard intervals also do not fully propagate model selection or parameter uncertainty."),
    comparison_notes = c(
      "All candidate structures are selected using training data only.",
      "This is retrospective evaluation using the published historical data vintage, not archived real-time releases.",
      "Main exogenous-model holdout forecasts use predicted, not actual, future CDD.",
      "AIC/BIC are interpreted within grids with the same response and differencing.",
      "STL and original-response models are compared by holdout error, not directly by AIC/BIC.",
      "A single 12-month holdout gives a descriptive ranking, not proof of general superiority."),
    package_versions = as.list(vapply(required_packages, function(p) as.character(utils::packageVersion(p)),
                                      character(1))),
    R_version = R.version.string)
  jsonlite::write_json(summary, file.path(out, "results_summary.json"),
                        pretty = TRUE, auto_unbox = TRUE, dataframe = "rows", digits = 16,
                        na = "null", null = "null")
  capture.output(utils::sessionInfo(), file = file.path(out, "session_info.txt"))
  # RDS stores fitted objects for inspection without rerunning the model grids.
  saveRDS(list(training = training_models, final = full_models,
                weather_training = weather_train, weather_final = weather_full,
                stl_training = stl_train, stl_final = stl_full),
           file.path(out, "fitted_models.rds"))
  cat("\nFINAL 2024 FORECASTS FOR THE LOWEST-RMSE FAMILY\n")
  print(winner_forecasts[, c("date", "family", "mean_gwh", "lower_95_gwh", "upper_95_gwh")],
        row.names = FALSE)
  cat("\nAnalysis completed. Outputs written to:", out, "\n")
  cat("Read interval limitations in results_summary.json and the accompanying report.\n")
  invisible(summary)
}

results <- main(PROJECT_DIR)
