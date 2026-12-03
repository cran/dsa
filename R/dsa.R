#' Seasonally adjust daily time series
#'
#' @description
#' `dsa()` seasonally and calendar adjusts a daily time series with the DSA
#' procedure (Ollech, 2021). The series is decomposed into a trend-cycle, a
#' day-of-the-week, a calendar (moving holiday), a day-of-the-month and a
#' day-of-the-year component, outliers and an irregular component. All STL
#' decompositions are computed with [stlpro::stl()].
#'
#' @details
#' ## The four steps
#'
#' 1. **Day-of-the-week effect.** STL with period 7 is applied to the series
#'    (`s_window1`, `t_window1`, `robust1`).
#' 2. **Calendar effects, outliers and forecast.** 29 February is removed
#'    and a RegARIMA model is fitted to the series adjusted in step 1. The
#'    model contains trigonometric terms for annual and monthly cycles
#'    (`fourier_number`), holiday regressors (`reg_create`, `reg_dummy`,
#'    `regressor`) and automatically detected outliers (`outlier`, `cval`,
#'    `outlier_types`, `delta`). It is used to estimate the calendar effects
#'    and to extend the series by `h` days, which reduces end-point problems
#'    of the STL filters in steps 3 and 4.
#' 3. **Day-of-the-month effect.** Every month is filled up to 31 days by
#'    spline interpolation, and STL with period 31 is applied (`s_window2`,
#'    `t_window2`, `robust2`).
#' 4. **Day-of-the-year effect.** STL with period 365 is applied to the
#'    series without 29 February (`s_window3`, `t_window3`, `robust3`,
#'    `inner3`, `outer3`, `reiterate3`).
#'
#' Setting `s_window1`, `s_window2` or `s_window3` to `NULL` skips the
#' respective step. Setting it to `"cv"` lets [stlpro::stl()] choose the
#' seasonal window by cross-validation. The window used is stored in
#' `stl[[i]]$call$s_window_used` of the result.
#'
#' Steps 3 and 4 use integer periods on an adjusted calendar on purpose,
#' although [stlpro::stl()] also supports non-integer periods such as 30.44
#' or 365.25. Effects that are tied to a calendar date, such as payments on
#' the first of the month or Christmas, are only captured precisely if the
#' same date always takes the same position within the seasonal cycle.
#'
#' ## Additive and multiplicative models
#'
#' With `multiplicative = TRUE`, the three STL steps use the multiplicative
#' decomposition of [stlpro::stl()], and the RegARIMA model in step 2 is
#' fitted to the logarithm of the series, so that calendar and outlier
#' effects are multiplicative as well. All values of `series` must then be
#' positive. Internally, the components are combined on the log scale.
#'
#' With `multiplicative = FALSE` (default), all components are additive.
#' Series with absolute values above 1e5 are then divided by `scaler` before
#' the adjustment and multiplied by it afterwards to avoid numerical problems
#' in the RegARIMA estimation.
#'
#' ## Mean correction
#'
#' With `mean_correction = TRUE` (default), the seasonal components are
#' centred so that their mean over all complete cycles is 0 (additive model)
#' or their geometric mean is 1 (multiplicative model). The calendar
#' component is centred over the complete years of the observation period,
#' without the forecast.
#'
#' ## Missing values
#'
#' Leading missing values are removed. All other missing values, including
#' days missing from the index of `series`, are imputed before the
#' adjustment: [stlpro::stl()] estimates the day-of-the-week pattern despite
#' the gaps, and each gap is filled with that pattern plus a trend that is
#' interpolated linearly across the gap (and held constant after the last
#' observation). The imputed values are part of the `original` series in the
#' result. Annual effects such as Christmas are not reflected in the imputed
#' values, so long gaps around such dates are better imputed beforehand.
#'
#' ## Runtime
#'
#' For long series, the automatic ARIMA model selection, the selection of
#' the number of trigonometric terms and the outlier detection can take a
#' while. Specify `model` (e.g. `c(3, 1, 0)`) and `fourier_number` to speed
#' things up, or set `outlier = FALSE` if the series has no influential
#' outliers.
#'
#' ## Renamed arguments
#'
#' From dsa 2.0.0, the remaining arguments were renamed to snake case.
#' The old names still work, but give a deprecation warning:
#'
#' | Old name | New name |
#' |---|---|
#' | `span.start` | `span_start` |
#' | `Log` | `multiplicative` |
#' | `include.constant` | `include_constant` |
#' | `s.window1` to `s.window3` | `s_window1` to `s_window3` |
#' | `t.window1` to `t.window3` | `t_window1` to `t_window3` |
#'
#' @param series An `xts` object with daily observations.
#' @param span_start First date of the period to be adjusted, e.g.
#'   `"2019-01-01"`. Earlier observations are not used. `NULL` (default)
#'   uses the whole series.
#' @param model ARIMA order `c(p, d, q)` of the non-seasonal part of the
#'   RegARIMA model. If `NULL` (default), the order is chosen by
#'   [forecast::auto.arima()], see `automodel` and `ic`.
#' @param multiplicative Logical. If `TRUE`, the series is decomposed
#'   multiplicatively: STL uses its multiplicative option and the RegARIMA
#'   model is fitted to the logarithm of the series. If `FALSE` (default),
#'   the decomposition is additive. See section *Additive and multiplicative
#'   models*.
#' @param automodel Regressors used for the automatic choice of the ARIMA
#'   order if `model = NULL`. `"reduced"` (default) uses 14 of the 48
#'   trigonometric terms and allows at most 3 autoregressive and 3 moving
#'   average terms. `"full"` uses all 48 terms.
#' @param ic Information criterion for the automatic choice of the ARIMA
#'   order: `"bic"` (default), `"aic"` or `"aicc"`. The number of
#'   trigonometric terms is always chosen by AICc.
#' @param include_constant Logical. Should the RegARIMA model contain a
#'   constant, or a drift if the model is differenced? Default `FALSE`.
#' @param fourier_number Number of sine-cosine pairs in the RegARIMA model
#'   that capture the annual and monthly cycles. If `NULL`, the number is
#'   chosen between 1 and `max_fourier` by AICc. Default `24`.
#' @param max_fourier Largest number of sine-cosine pairs considered if
#'   `fourier_number = NULL`. Default `30`.
#' @param s_window1,s_window2,s_window3 Seasonal window of STL for the
#'   day-of-the-week, day-of-the-month and day-of-the-year effect: an odd
#'   number of cycles (weeks, months or years) over which the seasonal
#'   pattern is smoothed, `"cv"` for selection by cross-validation, or `NULL`
#'   to skip the step. Larger values give more stable seasonal patterns.
#'   Defaults `53`, `53` and `13`.
#' @param t_window1,t_window2,t_window3 Trend window of STL for the three
#'   steps, in days. If `NULL` (default), the STL default
#'   `nextodd(ceiling(1.5 * period / (1 - 1.5 / s_window)))` is used.
#' @param cval Critical t-value for the outlier detection. If the detection
#'   fails, it is retried once with `cval + 2`. Default `7`.
#' @param robust1,robust2,robust3 Logical. Should robust STL (1 inner and 15
#'   outer iterations) instead of non-robust STL (2 inner iterations) be used
#'   in the respective step? Default `TRUE`. In step 4, `inner3` and `outer3`
#'   take precedence.
#' @param regressor User-defined regressors for the RegARIMA model, such as
#'   holiday dummies: a vector, matrix or `ts` with one row per day of the
#'   series without 29 February, e.g. created with [multi_xts2ts()].
#'   Requires `forecast_regressor`.
#' @param forecast_regressor Values of `regressor` for the forecast horizon:
#'   `h` rows and the same columns as `regressor`.
#' @param reg_create Names of holidays for which regressors are created
#'   automatically, as named by the timeDate package, e.g.
#'   `c("Easter", "Ascension")`. `NULL` (default) creates none.
#' @param reg_dummy How the `reg_create` holidays are modelled. If `NULL`
#'   (default), one regressor per holiday with triangular weights over the
#'   surrounding days is used. If `c(from, to)`, e.g. `c(-3, 4)`, one dummy
#'   is used for each day from `from` days before to `to` days after the
#'   holiday.
#' @param outlier Logical. Should outliers be detected and adjusted for?
#'   Default `TRUE`.
#' @param outlier_types Types of outliers to detect: any of `"AO"`
#'   (additive outlier), `"LS"` (level shift), `"TC"` (temporary change) and
#'   `"IO"` (innovational outlier). Default `c("AO", "LS", "TC")`.
#' @param delta Decay rate of temporary changes, between 0 and 1. Default
#'   `0.7`.
#' @param model_span Number of years at the end of the series used to
#'   estimate the RegARIMA model. `NULL` (default) uses the whole series.
#' @param feb29 How 29 February is treated in the result: `"sfac"` (default)
#'   interpolates the seasonal and calendar components, `"sa"` interpolates
#'   the seasonally adjusted series.
#' @param trend_month Length of the trend filter in months. The trend is a
#'   LOESS fit of the adjusted series over about `trend_month * 365 / 12`
#'   days. Default `3`.
#' @param outer3,inner3 Number of outer (robustness) and inner iterations of
#'   STL in step 4. If `NULL` (default), they follow from `robust3`.
#' @param h Forecast horizon in days. The result contains forecasts of all
#'   series for `h` days after the end of `series`. Default `365`.
#' @param reiterate3 Number of additional STL runs in step 4. Each run is
#'   applied to the series adjusted for the day-of-the-year effect found so
#'   far, and the seasonal components are combined (added, or multiplied if
#'   `multiplicative = TRUE`). Useful if a single run
#'   leaves residual annual seasonality. `NULL` (default) means a single run.
#' @param scaler Divisor for series with absolute values above 1e5 if
#'   `multiplicative = FALSE`. Default `1e7`.
#' @param mean_correction Logical. Should the seasonal and calendar
#'   components be centred? See section *Mean correction*. Default `TRUE`.
#' @param progress_bar Logical. Should a progress bar be shown? Default
#'   `TRUE`.
#' @param ... Only for the renamed arguments, see section
#'   *Renamed arguments*. Anything else gives an error.
#'
#' @return An object of class `daily`: a list with the elements
#' * `output`: `xts` with the seasonally and calendar adjusted series
#'   (`seas_adj`), the original series including imputed values and
#'   forecasts (`original`), the combined seasonal and calendar component
#'   (`sc_fac`) and the LOESS trend (`trend`).
#' * `fourier_terms`: number of sine-cosine pairs in the RegARIMA model.
#' * `reg`: the RegARIMA model, see [forecast::Arima()].
#' * `info`: character vector with the transformation used in the RegARIMA
#'   model (`"Log"` if `multiplicative = TRUE`, `"Level"` otherwise), the
#'   critical value `cval` and the forecast horizon `h`.
#' * `stl`: list of the three [stlpro::stl()] fits of steps 1, 3 and 4,
#'   with `NULL` for skipped steps. Their components are on the scale of
#'   `series`. With `multiplicative = TRUE`, the seasonal and remainder
#'   components are factors around 1.
#' * `outlier`: result of the outlier detection; `NULL` if
#'   `outlier = FALSE`, and the error condition if the detection failed.
#' * `sa_result`: `xts` with the original series (`original`) and the series
#'   after each step: `s1_adjusted`, `s1k1_adjusted`, `s1k1s2_adjusted` and
#'   `seas_adj`.
#' * `sa_result2`: `xts` with the original series adjusted for one component
#'   at a time: `s1_adjusted`, `k1_adjusted`, `s2_adjusted` and
#'   `s3_adjusted`.
#' * `sfac_result`: `xts` with the day-of-the-week (`s1_fac`), calendar
#'   (`cal_fac`), day-of-the-month (`s2_fac`) and day-of-the-year (`s3_fac`)
#'   components.
#'
#' @references
#' Cleveland, R. B., Cleveland, W. S., McRae, J. E. and Terpenning, I.
#' (1990). STL: A seasonal-trend decomposition procedure based on loess.
#' *Journal of Official Statistics*, 6(1), 3--73.
#'
#' Ollech, D. (2018). Seasonal adjustment of daily time series. *Deutsche
#' Bundesbank Discussion Paper* 41/2018.
#'
#' Ollech, D. (2021). Seasonal adjustment of daily time series. *Journal of
#' Time Series Econometrics*, 13(2), 235--264. \doi{10.1515/jtse-2020-0028}
#'
#' @seealso [output()] for an HTML report of the results, [get_sa()],
#'   [get_trend()] and [get_original()] to extract series,
#'   [stlpro::stl()] for the STL implementation, [daily_sim()] to simulate
#'   daily series.
#'
#' @author Daniel Ollech
#'
#' @examples
#' set.seed(5)
#' x <- daily_sim(n = 4)$original
#'
#' res <- dsa(x, model = c(3, 1, 0), fourier_number = 13, progress_bar = FALSE)
#' res
#' head(get_sa(res))
#'
#' \donttest{
#' # Multiplicative decomposition
#' res_mult <- dsa(
#'   x,
#'   multiplicative = TRUE,
#'   model = c(3, 1, 0),
#'   fourier_number = 13,
#'   progress_bar = FALSE
#' )
#' summary(res_mult$sfac_result)
#'
#' # Let stlpro choose the seasonal windows by cross-validation
#' res_cv <- dsa(
#'   x,
#'   s_window1 = "cv",
#'   s_window3 = "cv",
#'   model = c(3, 1, 0),
#'   fourier_number = 13,
#'   progress_bar = FALSE
#' )
#' sapply(res_cv$stl, function(fit) fit$call$s_window_used)
#'
#' # Missing values are imputed before the adjustment
#' x_gaps <- x
#' x_gaps[c(100:102, 500:530)] <- NA
#' res_gaps <- dsa(
#'   x_gaps,
#'   model = c(3, 1, 0),
#'   fourier_number = 13,
#'   progress_bar = FALSE
#' )
#' }
#'
#' @md
#' @export
dsa <- function(series,
                span_start = NULL,
                model = NULL,
                multiplicative = FALSE,
                automodel = "reduced",
                ic = "bic",
                include_constant = FALSE,
                fourier_number = 24,
                max_fourier = 30,
                s_window1 = "cv",
                s_window2 = "cv",
                s_window3 = "cv",
                t_window1 = NULL,
                t_window2 = NULL,
                t_window3 = NULL,
                cval = 7,
                robust1 = TRUE,
                robust2 = TRUE,
                robust3 = TRUE,
                regressor = NULL,
                forecast_regressor = NULL,
                reg_create = NULL,
                reg_dummy = NULL,
                outlier = TRUE,
                outlier_types = c("AO", "LS", "TC"),
                delta = 0.7,
                model_span = NULL,
                feb29 = "sfac",
                trend_month = 3,
                outer3 = NULL,
                inner3 = NULL,
                h = 365,
                reiterate3 = NULL,
                scaler = 1e7,
                mean_correction = TRUE,
                progress_bar = TRUE,
                ...) {
  # Renamed arguments ----------------------------------------------------------
  renamed <- .resolve_renamed_args(
    dots = list(...),
    supplied = names(match.call())[-1]
  )
  for (old in names(renamed)) {
    new <- .dsa_renamed_args[[old]]
    lifecycle::deprecate_warn(
      when = "2.0.0",
      what = sprintf("dsa(%s)", old),
      with = sprintf("dsa(%s)", new)
    )
    assign(new, renamed[[old]])
  }

  # Input checks and preparation -----------------------------------------------
  automodel <- match.arg(tolower(automodel), c("reduced", "full"))
  feb29 <- .match_feb29(feb29)
  .check_s_window(s_window1, "s_window1")
  .check_s_window(s_window2, "s_window2")
  .check_s_window(s_window3, "s_window3")

  if (multiplicative && min(series, na.rm = TRUE) <= 0) {
    stop(
      "`series` contains non-positive values, which are not allowed with ",
      "`multiplicative = TRUE`.",
      call. = FALSE
    )
  }
  .check_regressors(regressor, forecast_regressor, h)

  needs_scaling <- !multiplicative && max(abs(series), na.rm = TRUE) > 1e5
  original_series <- if (needs_scaling) series / scaler else series
  original_series <- .complete_daily_index(original_series)

  if (anyNA(original_series)) {
    original_series <- .impute_missing(
      original_series,
      multiplicative = multiplicative,
      s_window = s_window1,
      t_window = t_window1,
      robust = robust1
    )
  }

  pb <- NULL
  if (progress_bar) {
    pb <- utils::txtProgressBar(min = 0, max = 1, style = 3)
    on.exit(if (!is.null(pb)) close(pb), add = TRUE)
  }
  .tick(pb, 1 / 21)

  # Step 1: Day-of-the-week effect ---------------------------------------------
  .tick(pb, 2 / 21)
  if (is.null(span_start)) {
    span_start <- stats::start(original_series)
  }
  start_365 <- stats::start(xts2ts(original_series, 365))
  series_7 <- stats::ts(
    as.numeric(
      Scaler(original_series[paste0(span_start, "/")], Log = multiplicative)
    ),
    frequency = 7,
    start = start_365
  )

  stl_1 <- NULL
  sf1 <- NULL
  if (is.null(s_window1)) {
    s1 <- Descaler(series_7, Log = multiplicative)
  } else {
    stl_1 <- .fit_stl(
      series_7,
      s_window1,
      t_window1,
      robust1,
      multiplicative = multiplicative
    )
    sf1 <- .stl_part(stl_1, "seasonal")
    if (mean_correction) {
      sf1 <- sf1 - .full_cycle_mean(sf1)
    }
    s1 <- Descaler(series_7 - sf1, Log = multiplicative)
  }

  # Step 2: Calendar effects, outliers and forecast ----------------------------
  dates <- seq.Date(
    from = as.Date(xts::first(zoo::index(original_series))),
    to = as.Date(xts::last(zoo::index(original_series))),
    by = "days"
  )
  s1_xts <- xts::xts(s1, order.by = utils::tail(dates, length(s1)))
  s1_ts <- Scaler(xts2ts(s1_xts, 365), Log = multiplicative) # drops 29 Feb

  make_holidays <- function(original, original2) {
    if (is.null(reg_dummy)) {
      make_cal(
        holidays = reg_create,
        h = h,
        original = original,
        original2 = original2
      )
    } else {
      make_dummy(
        holidays = reg_create,
        from = reg_dummy[1],
        to = reg_dummy[2],
        h = h,
        original = original,
        original2 = original2
      )
    }
  }
  hol <- make_holidays(s1_xts, s1_ts)

  # Restrict the RegARIMA estimation to the last `model_span` years
  n_cut <- 0
  if (!is.null(model_span)) {
    full <- list(
      s1_ts = s1_ts,
      s1_xts = s1_xts,
      regressor = regressor,
      hol = hol
    )
    s1_ts <- stats::window(
      s1_ts,
      start = c(stats::end(s1_ts)[1] - model_span, stats::end(s1_ts)[2]),
      end = stats::end(s1_ts)
    )
    s1_xts <- ts2xts(s1_ts)
    n_cut <- length(full$s1_ts) - length(s1_ts)
    if (!is.null(regressor) && n_cut > 0) {
      regressor <- if (is.null(dim(regressor))) {
        regressor[-seq_len(n_cut)]
      } else {
        regressor[-seq_len(n_cut), , drop = FALSE]
      }
    }
    hol <- make_holidays(s1_xts, s1_ts)
  }

  # ARIMA order
  if (is.null(model)) {
    .tick(pb, 6 / 21)
    arima_order <- .select_arima_order(
      s1_ts,
      automodel = automodel,
      ic = ic,
      include_constant = include_constant,
      holidays = hol$mhol,
      regressor = regressor
    )
  } else {
    .tick(pb, 5 / 21)
    arima_order <- model
  }

  # Number of trigonometric terms
  n_fourier <- if (is.null(fourier_number)) {
    .select_fourier_number(
      s1_ts,
      order = arima_order,
      include_constant = include_constant,
      holidays = hol$mhol,
      regressor = regressor,
      max_fourier = max_fourier
    )
  } else {
    fourier_number
  }

  # Preliminary RegARIMA model
  xreg <- .build_xreg(forecast::fourier(s1_ts, n_fourier), hol$mhol, regressor)
  fit_regarima <- function(y, method) {
    forecast::Arima(
      y,
      order = arima_order,
      xreg = xreg,
      include.constant = include_constant,
      method = method
    )
  }
  prelim_model <- tryCatch(
    fit_regarima(s1_ts, "CSS-ML"),
    error = function(e) fit_regarima(s1_ts, "ML")
  )

  # Outliers
  .tick(pb, 8 / 21)
  cval_used <- cval
  ol <- NULL
  s1_ol <- s1_ts
  outlier_effect <- rep(0, length(s1_ts))
  if (outlier) {
    detect_outliers <- function(critical_value) {
      tryCatch(
        suppressWarnings(.outlier(
          series = s1_ts,
          model = prelim_model,
          cval = critical_value,
          delta = delta,
          types = outlier_types,
          holidays = cbind(hol$mhol, regressor),
          number.fourier = n_fourier
        )),
        error = function(e) e
      )
    }
    ol <- detect_outliers(cval)
    if (inherits(ol, "error")) {
      cval_used <- cval + 2
      ol <- detect_outliers(cval_used)
    }
    if (inherits(ol, "error")) {
      warning(
        "The outlier detection failed (", conditionMessage(ol), "). ",
        "The series has not been adjusted for outliers.",
        call. = FALSE
      )
    } else {
      s1_ol <- ol$series_adj
      outlier_effect <- ol$outlier_eff
    }
  }

  # Final RegARIMA model and forecast
  .tick(pb, 14 / 21)
  reg_model <- fit_regarima(s1_ol, "ML")
  xreg_fc <- .build_xreg(
    forecast::fourier(s1_ts, n_fourier, h = h),
    hol$lhol,
    forecast_regressor
  )
  colnames(xreg_fc) <- colnames(xreg)
  fc <- forecast::forecast(reg_model, h = h, xreg = xreg_fc)

  if (is.null(model_span)) {
    s1_fc <- stats::ts(
      c(fc$model$x, fc$mean),
      start = stats::start(s1_ts),
      frequency = 365
    )
  } else {
    s1_fc <- stats::ts(
      c(utils::head(full$s1_ts, n_cut), fc$model$x, fc$mean),
      start = stats::start(full$s1_ts),
      frequency = 365
    )
    # Outliers were estimated on the model span only
    outlier_effect <- c(rep(0, n_cut), as.numeric(outlier_effect))
    s1_ts <- full$s1_ts
    s1_xts <- full$s1_xts
    regressor <- full$regressor
    hol <- full$hol
  }

  # Calendar component
  coefs <- stats::coef(reg_model)
  cal_effect <- 0
  if (!is.null(reg_create)) {
    hol_all <- rbind(
      .as_xreg_matrix(hol$mhol, "hol"),
      .as_xreg_matrix(hol$lhol, "hol")
    )
    cal_effect <- cal_effect + .regression_effect(coefs, hol_all)
  }
  if (!is.null(regressor)) {
    reg_all <- rbind(
      .as_xreg_matrix(regressor, "reg"),
      .as_xreg_matrix(forecast_regressor, "reg")
    )
    cal_effect <- cal_effect + .regression_effect(coefs, reg_all)
  }
  k1 <- s1_fc - cal_effect
  cal_fac_ts <- s1_fc - k1
  if (mean_correction) {
    # Complete years of the observation period, without the forecast
    cal_observed <- stats::window(cal_fac_ts, end = stats::end(s1_ts))
    cal_fac_ts <- cal_fac_ts - .full_cycle_mean(cal_observed)
  }
  k1 <- Descaler(s1_fc - cal_fac_ts, Log = multiplicative)
  cal_fac <- ts2xts(cal_fac_ts)

  # Step 3: Day-of-the-month effect --------------------------------------------
  .tick(pb, 15 / 21)
  k1_31 <- .fill31(ts2xts(k1), fill = "spline")
  series_31 <- stats::ts(Scaler(k1_31, Log = multiplicative), frequency = 31)

  stl_2 <- NULL
  if (is.null(s_window2)) {
    s2 <- k1
    s2_fac <- ts2xts(s2 * 0)
  } else {
    stl_2 <- .fit_stl(
      series_31,
      s_window2,
      t_window2,
      robust2,
      multiplicative = multiplicative
    )
    sf2 <- stats::ts(
      as.numeric(.stl_part(stl_2, "seasonal")),
      start = stats::start(k1_31),
      frequency = 372
    )
    sf2 <- .drop31(
      sf2,
      new_start = stats::start(k1)[2],
      new_end = stats::end(k1)[2]
    )
    sf2 <- xts2ts(sf2, freq = 365)
    if (mean_correction) {
      sf2 <- sf2 - .full_cycle_mean(sf2)
    }
    s2 <- Descaler(Scaler(k1, Log = multiplicative) - sf2, Log = multiplicative)
    s2_fac <- ts2xts(sf2)
  }

  # Step 4: Day-of-the-year effect ---------------------------------------------
  .tick(pb, 16 / 21)
  series_365 <- Scaler(s2, Log = multiplicative)

  stl_3 <- NULL
  if (is.null(s_window3)) {
    s3_fac <- ts2xts(series_365 * 0)
  } else {
    stl_3 <- .fit_stl(
      series_365,
      s_window3,
      t_window3,
      robust3,
      inner = inner3,
      outer = outer3,
      multiplicative = multiplicative
    )
    if (!is.null(reiterate3)) {
      stl_3 <- .reiterate_stl(
        stl_3,
        series_365,
        times = reiterate3,
        multiplicative = multiplicative,
        s_window = s_window3,
        t_window = t_window3,
        robust = robust3,
        inner = inner3,
        outer = outer3
      )
    }
    sf3 <- .stl_part(stl_3, "seasonal")
    if (mean_correction) {
      sf3 <- sf3 - .full_cycle_mean(sf3)
    }
    s3_fac <- ts2xts(sf3)
  }

  # Extend the series and the day-of-the-week component by `h` days -----------
  .tick(pb, 17 / 21)
  dates_ext <- seq.Date(
    from = as.Date(xts::first(zoo::index(s1_xts))),
    to = as.Date(xts::last(zoo::index(original_series))) + h,
    by = "days"
  )
  date_grid <- xts::xts(rep(NA, length(dates_ext)), order.by = dates_ext)

  s1_x <- xts::merge.xts(ts2xts(s1_fc), date_grid)[, 1]

  outlier_ts <- stats::ts(
    as.numeric(outlier_effect),
    start = stats::start(s1_ts),
    frequency = 365
  )
  outliers <- xts::merge.xts(ts2xts(outlier_ts), date_grid)[, 1]
  outliers[is.na(outliers)] <- xts::last(outliers[!is.na(outliers)])

  if (is.null(sf1)) {
    original_forecast <- s1_x + outliers
    s1_fac <- xts::xts(
      rep(0, nrow(original_forecast)),
      order.by = zoo::index(original_forecast)
    )
  } else {
    sf1_ext <- .day_split(sf1, use = "ets", h = h)$sf
    s1_fac <- xts::xts(
      sf1_ext,
      order.by = seq.Date(
        from = as.Date(xts::first(zoo::index(s1_xts))),
        length.out = length(sf1_ext),
        by = "days"
      )
    )
    original_forecast <- s1_x + outliers + s1_fac
  }

  # Undo small rounding differences, which become large after exp()
  original_forecast <- original_forecast -
    as.numeric(original_forecast[1]) +
    as.numeric(series_7[1])

  # Fill in 29 February
  original_forecast <- .fill_up(
    original_forecast,
    Scaler(original_series, Log = multiplicative)
  )
  if (feb29 == "sfac") {
    dates_fac <- seq.Date(
      from = stats::start(s3_fac),
      to = stats::end(s3_fac),
      by = "days"
    )
    s3_fac <- .fill_feb29(s3_fac, dates_fac)
    s2_fac <- .fill_feb29(s2_fac, dates_fac)
    cal_fac <- .fill_feb29(cal_fac, dates_fac)
  }

  # Final series ---------------------------------------------------------------
  .tick(pb, 18 / 21)
  descale <- function(x) Descaler(x, Log = multiplicative)

  original_xts <- descale(original_forecast)
  s1_xts <- descale(original_forecast - s1_fac)
  k1_xts <- descale(original_forecast - s1_fac - cal_fac)
  s2_xts <- descale(original_forecast - s1_fac - cal_fac - s2_fac)
  s3_xts <- descale(original_forecast - s1_fac - cal_fac - s2_fac - s3_fac)

  sa_result <- xts::merge.xts(original_xts, s1_xts, k1_xts, s2_xts, s3_xts)
  colnames(sa_result) <- c(
    "original", "s1_adjusted", "s1k1_adjusted", "s1k1s2_adjusted", "seas_adj"
  )

  sa_result2 <- xts::merge.xts(
    original_xts,
    descale(original_forecast - s1_fac),
    descale(original_forecast - cal_fac),
    descale(original_forecast - s2_fac),
    descale(original_forecast - s3_fac)
  )
  colnames(sa_result2) <- c(
    "original", "s1_adjusted", "k1_adjusted", "s2_adjusted", "s3_adjusted"
  )

  # Trend: LOESS over about `trend_month` months (odd number of days)
  n_trend <- ceiling(365 / (12 / trend_month))
  if (n_trend %% 2 == 0) {
    n_trend <- n_trend + 1
  }
  sa_values <- as.numeric(s3_xts)
  t_index <- seq_along(sa_values)
  trend_fit <- stats::loess(
    sa_values ~ t_index,
    span = n_trend / length(sa_values)
  )
  trend <- xts::xts(
    stats::predict(trend_fit, newdata = data.frame(t_index = t_index)),
    order.by = zoo::index(s3_xts)
  )

  # Output ---------------------------------------------------------------------
  output <- xts::merge.xts(
    s3_xts,
    original_xts,
    descale(s1_fac + cal_fac + s2_fac + s3_fac),
    trend
  )
  colnames(output) <- c("seas_adj", "original", "sc_fac", "trend")

  sfac_result <- descale(xts::merge.xts(s1_fac, cal_fac, s2_fac, s3_fac))
  colnames(sfac_result) <- c("s1_fac", "cal_fac", "s2_fac", "s3_fac")
  zoo::index(sfac_result) <- as.Date(zoo::index(sfac_result))

  if (feb29 == "sa") {
    is_feb29 <- format(zoo::index(output$seas_adj), "%m-%d") == "02-29"
    output$seas_adj[is_feb29] <- NA
    output$seas_adj <- zoo::na.spline(output$seas_adj)
    output$sc_fac[is_feb29] <- descale(
      Scaler(output$original[is_feb29], Log = multiplicative) -
        Scaler(output$seas_adj[is_feb29], Log = multiplicative)
    )
    sfac_result$s3_fac[is_feb29] <- descale(
      Scaler(output$sc_fac[is_feb29], Log = multiplicative) -
        Scaler(sfac_result$s1_fac[is_feb29], Log = multiplicative)
    )
    sa_result$seas_adj[is_feb29] <- output$seas_adj[is_feb29]
  }

  if (needs_scaling) {
    sa_result <- sa_result * scaler
    sa_result2 <- sa_result2 * scaler
    sfac_result <- sfac_result * scaler
    output <- output * scaler
    stl_1 <- .rescale_stl(stl_1, scaler)
    stl_2 <- .rescale_stl(stl_2, scaler)
    stl_3 <- .rescale_stl(stl_3, scaler)
  }

  info <- c(
    transformation = if (multiplicative) "Log" else "Level",
    cval = cval,
    h = h
  )

  result <- structure(
    list(
      output = output,
      fourier_terms = n_fourier,
      reg = reg_model,
      info = info,
      stl = list(stl_1, stl_2, stl_3),
      outlier = ol,
      sa_result = sa_result,
      sa_result2 = sa_result2,
      sfac_result = sfac_result
    ),
    class = "daily"
  )

  .tick(pb, 1)
  if (!is.null(pb)) {
    close(pb)
    pb <- NULL
  }

  if (cval_used > cval && !inherits(ol, "error")) {
    message(
      "No outliers could be computed with `cval = ", cval, "`. ",
      "The critical value has been increased to ", cval_used, "."
    )
  }

  result
}


# Internal helpers -------------------------------------------------------------

# Old argument names of dsa() and their replacements
.dsa_renamed_args <- c(
  span.start = "span_start",
  Log = "multiplicative",
  include.constant = "include_constant",
  s.window1 = "s_window1",
  s.window2 = "s_window2",
  s.window3 = "s_window3",
  t.window1 = "t_window1",
  t.window2 = "t_window2",
  t.window3 = "t_window3"
)

# Checks the arguments passed via `...` and returns them as a named list,
# keyed by their old names
.resolve_renamed_args <- function(dots, supplied) {
  if (length(dots) == 0) {
    return(list())
  }

  old <- names(dots)
  if (is.null(old) || any(old == "")) {
    stop("All arguments passed to `...` must be named.", call. = FALSE)
  }

  unknown <- setdiff(old, names(.dsa_renamed_args))
  if (length(unknown) > 0) {
    stop(
      "Unused argument", if (length(unknown) > 1) "s", ": ",
      paste0("`", unknown, "`", collapse = ", "),
      call. = FALSE
    )
  }

  new <- unname(.dsa_renamed_args[old])
  clash <- new %in% supplied
  if (any(clash)) {
    stop(
      "Supply either `", old[clash][1], "` or `", new[clash][1], "`, ",
      "not both.",
      call. = FALSE
    )
  }

  dots
}

.match_feb29 <- function(feb29) {
  if (feb29 %in% c("scfac", "sc_fac")) {
    feb29 <- "sfac"
  }
  match.arg(feb29, c("sfac", "sa"))
}

.check_s_window <- function(s_window, arg) {
  if (is.character(s_window) && !identical(s_window, "cv")) {
    stop(
      "`", arg, "` must be an odd number, \"cv\" or NULL.",
      call. = FALSE
    )
  }
  invisible(s_window)
}

.check_regressors <- function(regressor, forecast_regressor, h) {
  if (!is.null(regressor) && is.null(forecast_regressor)) {
    stop(
      "`forecast_regressor` must be supplied together with `regressor`.",
      call. = FALSE
    )
  }
  if (is.null(forecast_regressor)) {
    return(invisible(NULL))
  }
  if (NROW(forecast_regressor) != h) {
    warning(
      "`forecast_regressor` should contain ", h, " observations per ",
      "regressor.",
      call. = FALSE
    )
  }
  if (NCOL(regressor) != NCOL(forecast_regressor)) {
    stop(
      "`regressor` has ", NCOL(regressor), " columns and ",
      "`forecast_regressor` has ", NCOL(forecast_regressor), ". ",
      "They need to contain the same variables.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

# Puts the series on a complete daily grid; missing days become NA
.complete_daily_index <- function(x) {
  times <- as.POSIXlt(seq.Date(
    from = as.Date(xts::first(zoo::index(x))),
    to = as.Date(xts::last(zoo::index(x))),
    by = "days"
  ))
  attr(times, "tzone") <- "GMT"
  attr(zoo::index(x), "tzone") <- "GMT"
  times <- round(times, "days")
  grid <- xts::xts(rep(NA, length(times)), order.by = times)
  x <- xts::merge.xts(grid, x)[, 2]
  zoo::index(x) <- as.Date(zoo::index(x))
  x
}

# Removes leading NAs and imputes all other NAs with the STL day-of-the-week
# component plus a linearly interpolated trend
.impute_missing <- function(x, multiplicative, s_window, t_window, robust) {
  n_leading <- which(!is.na(x))[1] - 1
  if (n_leading > 0) {
    x <- x[-seq_len(n_leading)]
  }

  missing <- is.na(as.numeric(x))
  n_missing <- sum(missing)
  if (n_missing > 0) {
    y <- as.numeric(x)
    if (multiplicative) {
      y <- log(y)
    }

    fit <- .fit_stl(
      stats::ts(y, frequency = 7),
      s_window = if (is.null(s_window)) 53 else s_window,
      t_window = t_window,
      robust = robust,
      multiplicative = multiplicative
    )
    trend <- as.numeric(.stl_part(fit, "trend"))
    trend[missing] <- NA
    trend <- zoo::na.approx(trend, rule = 2)

    imputed <- (trend + as.numeric(.stl_part(fit, "seasonal")))[missing]
    if (multiplicative) {
      imputed <- exp(imputed)
    }
    x[missing] <- imputed

    # Fallback for gaps that STL could not bridge
    if (anyNA(x)) {
      x <- zoo::na.locf(x)
    }
  }

  message(
    if (n_missing > 0) {
      paste0(
        n_missing, " missing value", if (n_missing > 1) "s", " imputed from ",
        "the day-of-the-week pattern (stlpro::stl()) and an interpolated ",
        "trend. "
      )
    },
    if (n_leading > 0) {
      paste0(
        n_leading, " leading missing value", if (n_leading > 1) "s",
        " removed. "
      )
    },
    "You might want to impute the series before calling dsa()."
  )
  x
}

.tick <- function(pb, value) {
  if (!is.null(pb)) {
    utils::setTxtProgressBar(pb, value)
  }
  invisible(NULL)
}

# Fits STL with stlpro. `x` is on dsa's working scale, i.e. in logs if
# `multiplicative = TRUE`. In that case, STL is applied to exp(x) with its
# multiplicative option, so the fit itself is on the original scale; use
# .stl_part() to get its components on the working scale.
# Like stats::stl(), `robust` only sets the defaults for `inner` and `outer`,
# and explicitly given values take precedence.
.fit_stl <- function(x,
                     s_window,
                     t_window = NULL,
                     robust = TRUE,
                     inner = NULL,
                     outer = NULL,
                     multiplicative = FALSE) {
  # stlpro selects s_window by cross-validation if it is NULL
  if (identical(s_window, "cv")) {
    s_window <- NULL
  }
  if (multiplicative) {
    x <- exp(x)
  }

  if (is.null(inner) && is.null(outer)) {
    return(stlpro::stl(
      x,
      s_window = s_window,
      t_window = t_window,
      robust = robust,
      multiplicative = multiplicative
    ))
  }

  if (is.null(inner)) {
    inner <- if (robust) 1 else 2
  }
  if (is.null(outer)) {
    outer <- if (robust) 15 else 0
  }
  stlpro::stl(
    x,
    s_window = s_window,
    t_window = t_window,
    inner = inner,
    outer = outer,
    robust = NULL,
    multiplicative = multiplicative
  )
}

# Runs STL `times` more on the seasonally adjusted series and combines the
# seasonal components. `x` is on the working scale, see .fit_stl().
.reiterate_stl <- function(fit, x, times, multiplicative, ...) {
  seasonal <- .stl_part(fit, "seasonal")
  x_iter <- x
  for (i in seq_len(times)) {
    x_iter <- x_iter - .stl_part(fit, "seasonal")
    fit <- .fit_stl(x_iter, multiplicative = multiplicative, ...)
    seasonal <- seasonal + .stl_part(fit, "seasonal")
  }

  sa <- x - seasonal
  if (multiplicative) {
    fit$seasonal <- exp(seasonal)
    fit$sa <- exp(sa)
    fit$remainder <- fit$sa / fit$trend
  } else {
    fit$seasonal <- seasonal
    fit$sa <- sa
    fit$remainder <- sa - fit$trend
  }
  fit
}

.rescale_stl <- function(fit, factor) {
  if (is.null(fit)) {
    return(NULL)
  }
  for (component in c("seasonal", "trend", "remainder", "sa")) {
    fit[[component]] <- fit[[component]] * factor
  }
  fit
}

# Mean over all complete cycles of a seasonal ts (over all values if there is
# not a single complete cycle)
.full_cycle_mean <- function(x) {
  first <- stats::start(x)
  last <- stats::end(x)
  end_full <- c(last[1], first[2])
  if (first[2] > last[2]) {
    end_full[1] <- end_full[1] - 1
  }
  if (end_full[1] <= first[1]) {
    return(mean(as.numeric(x)))
  }
  full_cycles <- stats::window(x, start = first, end = end_full)
  mean(utils::head(as.numeric(full_cycles), -1))
}

.select_arima_order <- function(y,
                                automodel,
                                ic,
                                include_constant,
                                holidays,
                                regressor) {
  fourier_terms <- forecast::fourier(y, 24)

  if (automodel == "reduced") {
    fallback <- c(3, 1, 0)
    fit <- tryCatch(
      forecast::auto.arima(
        y,
        stepwise = TRUE,
        max.d = 1,
        max.p = 3,
        max.q = 3,
        seasonal = FALSE,
        ic = ic,
        xreg = .build_xreg(
          fourier_terms[, c(1:10, 23:24, 47:48)],
          holidays,
          regressor
        )
      ),
      error = function(e) e
    )
  } else {
    fallback <- c(1, 1, 0)
    fit <- tryCatch(
      forecast::auto.arima(
        y,
        stepwise = TRUE,
        max.d = 1,
        seasonal = FALSE,
        allowdrift = include_constant,
        ic = ic,
        xreg = .build_xreg(fourier_terms, holidays, regressor)
      ),
      error = function(e) e
    )
  }

  if (inherits(fit, "error")) {
    warning(
      "The ARIMA order could not be determined automatically and has been ",
      "set to (", paste(fallback, collapse = ", "), "). ",
      "You might want to specify `model`.",
      call. = FALSE
    )
    return(fallback)
  }
  fit$arma[c(1, 6, 2)]
}

# Chooses the number of sine-cosine pairs by AICc; 24 if all fits fail
.select_fourier_number <- function(y,
                                   order,
                                   include_constant,
                                   holidays,
                                   regressor,
                                   max_fourier) {
  aicc <- vapply(
    seq_len(max_fourier),
    function(k) {
      fit <- tryCatch(
        forecast::Arima(
          y,
          order = order,
          include.constant = include_constant,
          xreg = .build_xreg(forecast::fourier(y, k), holidays, regressor),
          method = "CSS-ML"
        ),
        error = function(e) NULL
      )
      if (is.null(fit)) NA_real_ else fit$aicc
    },
    numeric(1)
  )

  if (all(is.na(aicc))) 24 else which.min(aicc)
}

# Converts regressors to a plain numeric matrix with prefixed column names, so
# that their coefficients can be identified by name
.as_xreg_matrix <- function(x, prefix) {
  if (is.null(x)) {
    return(NULL)
  }
  names_x <- colnames(x)
  m <- matrix(as.numeric(as.matrix(x)), nrow = NROW(x))
  colnames(m) <- if (!is.null(names_x)) {
    paste0(prefix, "_", names_x)
  } else if (ncol(m) == 1) {
    prefix
  } else {
    paste0(prefix, "_", seq_len(ncol(m)))
  }
  m
}

.build_xreg <- function(fourier_terms, holidays = NULL, regressor = NULL) {
  parts <- list(
    fourier_terms,
    .as_xreg_matrix(holidays, "hol"),
    .as_xreg_matrix(regressor, "reg")
  )
  parts <- parts[!vapply(parts, is.null, logical(1))]

  n_rows <- vapply(parts, NROW, integer(1))
  if (length(unique(n_rows)) > 1) {
    stop(
      "The regressors need one row per day of the series without ",
      "29 February (", n_rows[1], "), but have ",
      paste(unique(n_rows[-1]), collapse = " and "), ".",
      call. = FALSE
    )
  }
  do.call(cbind, parts)
}

.regression_effect <- function(coefs, x) {
  beta <- coefs[colnames(x)]
  if (anyNA(beta)) {
    stop(
      "No RegARIMA coefficients found for: ",
      paste(colnames(x)[is.na(beta)], collapse = ", "),
      call. = FALSE
    )
  }
  drop(x %*% beta)
}

# Fills 29 February in a component by spline interpolation
.fill_feb29 <- function(x, dates) {
  grid <- xts::xts(seq_along(dates), order.by = dates)
  zoo::na.spline(xts::merge.xts(x, grid)[, 1])
}

# Components of an STL fit on dsa's working scale, so that they add up: in
# logs for multiplicative stlpro::stl() fits. Also works for stats::stl()
# fits from results created with dsa < 2.0.0, which are already additive.
.stl_part <- function(fit, part = c("seasonal", "trend", "remainder")) {
  part <- match.arg(part)
  if (is.null(fit)) {
    return(NULL)
  }
  if (inherits(fit, "stl")) {
    return(fit$time.series[, part])
  }
  if (.is_multiplicative_stl(fit)) {
    return(log(fit[[part]]))
  }
  fit[[part]]
}

.is_multiplicative_stl <- function(fit) {
  inherits(fit, "stlpro") && isTRUE(fit$call$multiplicative)
}

# Describes the STL model for the HTML report of output()
.stl_model_label <- function(fit, info) {
  if (inherits(fit, "stlpro")) {
    if (.is_multiplicative_stl(fit)) {
      return("multiplicative decomposition")
    }
    return("additive decomposition")
  }
  if (identical(unname(info[1]), "Log")) {
    "log transformation"
  } else {
    "no transformation"
  }
}

.s_window_used <- function(fit) {
  if (is.null(fit)) {
    return(NA_integer_)
  }
  if (inherits(fit, "stl")) {
    return(as.integer(fit$win[["s"]]))
  }
  s_window <- fit$call$s_window_used
  if (is.null(s_window)) {
    s_window <- fit$call$s_window
  }
  as.integer(s_window)
}

.plot_stl <- function(fit) {
  # Registers the plot method for stlpro objects
  requireNamespace("stlpro", quietly = TRUE)
  graphics::plot(fit)
}
