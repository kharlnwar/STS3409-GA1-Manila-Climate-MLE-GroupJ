# Manila Climate Analytics | Statistical functions and Shiny server
# The shared data are read once when Shiny sources this file.
library(shiny)
library(plotly)
source("clean_data.R", local = TRUE)
manila_data <- tryCatch(clean_data(), error = function(e) e)

# 1. Maximum likelihood, information and interval estimates -------------

# Date coverage and maximum likelihood calculations.
end50 <- function(d) { y<-as.integer(format(d,'%Y'))+50L; md<-format(d,'%m-%d'); if(md=='02-29' && !(y%%4==0 && (y%%100!=0 || y%%400==0))) md<-'02-28'; as.Date(paste(y,md,sep='-'))-1 }

# ---------- Statistical engine: natural parameters ----------
pnames <- function(dist) switch(dist,Normal=c('mu','sigma'),Gamma=c('shape','rate'),Weibull=c('shape','scale'),Exponential='rate')
loglik <- function(p,x,dist) {
  if (any(!is.finite(p)) || (dist=='Normal' && p[2]<=0) || (dist!='Normal' && any(p<=0))) return(-Inf)
  v <- switch(dist,Normal=dnorm(x,p[1],p[2],log=TRUE),Gamma=dgamma(x,p[1],rate=p[2],log=TRUE),
              Weibull=dweibull(x,p[1],p[2],log=TRUE),Exponential=dexp(x,p[1],log=TRUE))
  sum(v)
}
score <- function(p,x,dist) {
  n <- length(x)
  switch(dist,Normal=c(sum(x-p[1])/p[2]^2,-n/p[2]+sum((x-p[1])^2)/p[2]^3),
         Gamma=c(n*(log(p[2])-digamma(p[1]))+sum(log(x)),n*p[1]/p[2]-sum(x)),
         Weibull={ z <- log(x)-log(p[2]); t <- exp(p[1]*z); c(n/p[1]+sum(z)-sum(t*z),p[1]*(sum(t)-n)/p[2]) },
         Exponential=n/p[1]-sum(x))
}
expected_info <- function(p,n,dist) {
  g <- -digamma(1)
  n*switch(dist,Normal=diag(c(1/p[2]^2,2/p[2]^2)),
    Gamma=matrix(c(trigamma(p[1]),-1/p[2],-1/p[2],p[1]/p[2]^2),2),
    Weibull=matrix(c((pi^2/6+(1-g)^2)/p[1]^2,(g-1)/p[2],(g-1)/p[2],p[1]^2/p[2]^2),2),
    Exponential=matrix(1/p[1]^2,1))
}
fit_mle <- function(x,dist) {
  n <- length(x); m <- mean(x); s <- sqrt(mean((x-m)^2))
  if (n<5 || !is.finite(s) || s<=0) stop('At least five nonconstant observations are required.')
  if (dist!='Normal' && any(x<=0)) stop('Positive observations required for this model.')
  if (dist=='Normal') p <- c(m,s)
  if (dist=='Exponential') p <- 1/m
  if (dist=='Gamma') {
    target <- log(m)-mean(log(x)); a <- uniroot(function(a) log(a)-digamma(a)-target,c(1e-6,1e9),tol=1e-10)$root
    p <- c(a,a/m)
  }
  if (dist=='Weibull') {
    lx <- log(x); centered <- lx-mean(lx)
    eq <- function(k) { w <- exp(k*centered-max(k*centered)); 1/k-sum(w*centered)/sum(w) }
    k <- uniroot(eq,c(1e-6,1e7),tol=1e-10)$root
    a <- k*lx; p <- c(k,exp((max(a)+log(mean(exp(a-max(a)))))/k))
  }
  names(p) <- pnames(dist)
  # Coordinate transform makes curvature and profiling numerically stable.
  to_z <- function(p) if(dist=='Normal') c((p[1]-m)/s,log(p[2]/s)) else log(p)
  from_z <- function(z) if(dist=='Normal') c(m+s*z[1],s*exp(z[2])) else exp(z)
  z <- to_z(p)
  llz <- function(z) { v <- loglik(from_z(z),x,dist); if(is.finite(v)) v else -1e300 }
  jac <- if(dist=='Normal') c(s,p[2]) else p
  D <- diag(as.numeric(1/jac),nrow=length(p))
  # The Hessian of negative log-likelihood is already observed information.
  obs <- D %*% optimHess(z,function(z) -llz(z)) %*% D
  ei <- expected_info(p,n,dist)
  dimnames(obs) <- dimnames(ei) <- list(names(p),names(p))
  cov <- solve(ei)
  list(p=p,z=z,to_z=to_z,from_z=from_z,llz=llz,ll=loglik(p,x,dist),score=score(p,x,dist),
       observed=obs,expected=ei,cov=cov,jac=jac,n=n,x=x,dist=dist)
}
profile_at <- function(f,j,zval) {
  z <- f$z; z[j] <- zval
  if(length(z)==1) return(f$llz(z))
  k <- setdiff(seq_along(z),j)
  fn <- function(v) { zz <- z; zz[k] <- v; f$llz(zz) }
  # Closed-form nuisance MLEs when available. Other profiles use a scalar search.
  x <- f$x; p <- f$from_z(z)
  if(f$dist=='Normal') {
    if(j==1) p[2] <- sqrt(mean((x-p[1])^2)) else p[1] <- mean(x)
    return(loglik(p,x,f$dist))
  }
  if(f$dist=='Gamma' && j==1) {
    p[2] <- p[1]/mean(x); return(loglik(p,x,f$dist))
  }
  if(f$dist=='Gamma' && j==2) {
    target <- log(p[2])+mean(log(x))
    p[1] <- uniroot(function(a) digamma(a)-target,c(1e-12,1e12),tol=1e-10)$root
    return(loglik(p,x,f$dist))
  }
  if(f$dist=='Weibull' && j==1) {
    a <- p[1]*log(x); p[2] <- exp((max(a)+log(mean(exp(a-max(a)))))/p[1])
    return(loglik(p,x,f$dist))
  }
  optimize(fn,interval=f$z[k]+c(-12,12),maximum=TRUE,tol=1e-9)$objective
}
profile_ci <- function(f,j,level) {
  cutoff <- qchisq(level,1); center <- f$z[j]
  objective <- function(z) 2*(f$ll-profile_at(f,j,z))-cutoff
  se <- sqrt(f$cov[j,j])/f$jac[j]
  endpoint <- function(direction) {
    step <- max(1e-5,se*qnorm((1+level)/2)); b <- center+direction*step
    for(i in 1:25) {
      if(is.finite(objective(b)) && objective(b)>=0) {
        root <- uniroot(objective,sort(c(center,b)),tol=1e-10)$root
        z <- f$z; z[j] <- root; return(f$from_z(z)[j])
      }
      step <- step*1.7; if(step>20) break; b <- center+direction*step
    }
    NA_real_
  }
  c(endpoint(-1),endpoint(1))
}
density_fun <- function(x,f) switch(f$dist,Normal=dnorm(x,f$p[1],f$p[2]),Gamma=dgamma(x,f$p[1],rate=f$p[2]),Weibull=dweibull(x,f$p[1],f$p[2]),Exponential=dexp(x,f$p[1]))
cdf_fun <- function(x,f) switch(f$dist,Normal=pnorm(x,f$p[1],f$p[2]),Gamma=pgamma(x,f$p[1],rate=f$p[2]),Weibull=pweibull(x,f$p[1],f$p[2]),Exponential=pexp(x,f$p[1]))
quantile_fun <- function(q,f) switch(f$dist,Normal=qnorm(q,f$p[1],f$p[2]),Gamma=qgamma(q,f$p[1],rate=f$p[2]),Weibull=qweibull(q,f$p[1],f$p[2]),Exponential=qexp(q,f$p[1]))
model_formula <- function(dist) switch(dist,
 Normal='l(mu,sigma) = -n log(sigma) - n log(2*pi)/2 - sum((x-mu)^2)/(2*sigma^2)',
 Gamma='l(a,b) = n*a*log(b) - n*lgamma(a) + (a-1)*sum(log(x)) - b*sum(x) [shape a, rate b]',
 Weibull='l(k,l) = n log(k) - n*k*log(l) + (k-1)*sum(log(x)) - sum((x/l)^k) [shape k, scale l]',
 Exponential='l(b) = n log(b) - b*sum(x) [rate b]')

# 2. Complete seasons and block bootstrap -------------------------------

# Temporal sampling and cluster bootstrap for the Manila climate dashboard.
# Base R only. The application's fit_mle(x, dist) function must be available.
# Seasons are fixed calendar subsets, not diagnosed monsoon onset dates.

season_label <- function(scope) {
  scope <- match.arg(scope, c("all", "wet", "dry"))
  switch(scope,
    all = "Full calendar years (January-December)",
    wet = "Wet-season subset (June-November)",
    dry = "Dry-season subset (December-May)"
  )
}

season_bounds <- function(year, scope) {
  scope <- match.arg(scope, c("all", "wet", "dry"))
  year <- as.integer(year)
  if (length(year) != 1L || is.na(year)) stop("A single valid block year is required.")
  start <- switch(scope,
    all = sprintf("%04d-01-01", year),
    wet = sprintf("%04d-06-01", year),
    dry = sprintf("%04d-12-01", year - 1L)
  )
  end <- switch(scope,
    all = sprintf("%04d-12-31", year),
    wet = sprintf("%04d-11-30", year),
    dry = sprintf("%04d-05-31", year)
  )
  c(as.Date(start), as.Date(end))
}

seasonal_sample <- function(d, scope = "all", complete_only = TRUE) {
  scope <- match.arg(scope, c("all", "wet", "dry"))
  if (!is.data.frame(d) || !all(c("Date", "Value") %in% names(d))) {
    stop("Seasonal sampling requires a data frame with Date and Value columns.")
  }
  if (!nrow(d)) stop("No daily records are available in this date range.")
  if (!is.numeric(d$Value)) stop("Climate values must be numeric.")
  if (!inherits(d$Date, "Date")) {
    d$Date <- tryCatch(as.Date(d$Date), error = function(e) rep(as.Date(NA), nrow(d)))
  }
  if (anyNA(d$Date)) stop("Invalid dates cannot be used in seasonal sampling.")
  if ("Variable" %in% names(d) && length(unique(d$Variable)) != 1L) {
    stop("Select one climate variable before seasonal sampling.")
  }
  if (anyDuplicated(d$Date)) stop("Duplicate dates are not allowed in seasonal sampling.")
  if (!is.logical(complete_only) || length(complete_only) != 1L || is.na(complete_only)) {
    stop("complete_only must be TRUE or FALSE.")
  }
  d <- d[order(d$Date), , drop = FALSE]
  rownames(d) <- NULL
  year <- as.integer(format(d$Date, "%Y"))
  month <- as.integer(format(d$Date, "%m"))
  keep <- switch(scope,
    all = rep(TRUE, nrow(d)),
    wet = month >= 6L & month <= 11L,
    dry = month == 12L | month <= 5L
  )
  d$BlockYear <- year + if (scope == "dry") as.integer(month == 12L) else 0L
  selected <- d[keep, , drop = FALSE]

  # Include empty years inside the selected period in the audit. For a dry
  # season, the block year is the year containing January through May.
  first_year <- min(year)
  last_year <- max(year)
  if (scope == "dry" && any(year == last_year & month == 12L)) {
    last_year <- last_year + 1L
  }
  block_years <- seq.int(first_year, last_year)
  audits <- lapply(block_years, function(y) {
    bounds <- season_bounds(y, scope)
    expected <- seq(bounds[1], bounds[2], by = "day")
    rows <- selected[selected$BlockYear == y, , drop = FALSE]
    good <- rows[is.finite(rows$Value), , drop = FALSE]
    complete <- length(expected) == nrow(good) &&
      identical(as.numeric(expected), as.numeric(good$Date))
    data.frame(
      BlockYear = y,
      Start = as.character(bounds[1]),
      End = as.character(bounds[2]),
      Expected.days = length(expected),
      Observed.days = nrow(rows),
      Valid.days = nrow(good),
      Missing.days = length(expected) - nrow(good),
      Invalid.values = sum(!is.finite(rows$Value)),
      Complete = complete,
      Included = complete || (!isTRUE(complete_only) && nrow(good) > 0L),
      stringsAsFactors = FALSE
    )
  })
  audit <- do.call(rbind, audits)
  eligible <- selected[is.finite(selected$Value), , drop = FALSE]
  if (isTRUE(complete_only)) {
    eligible <- eligible[eligible$BlockYear %in% audit$BlockYear[audit$Complete], , drop = FALSE]
  }
  rownames(eligible) <- NULL
  blocks <- split(eligible, factor(eligible$BlockYear, levels = sort(unique(eligible$BlockYear))), drop = TRUE)
  counts <- list(
    input_days = nrow(d),
    season_days = nrow(selected),
    valid_season_days = sum(is.finite(selected$Value)),
    retained_days = nrow(eligible),
    out_of_season_days = sum(!keep),
    invalid_season_days = sum(!is.finite(selected$Value)),
    valid_days_in_incomplete_blocks = if (isTRUE(complete_only)) {
      sum(is.finite(selected$Value)) - nrow(eligible)
    } else 0L,
    complete_blocks = sum(audit$Complete),
    incomplete_blocks = sum(!audit$Complete),
    retained_blocks = length(blocks)
  )
  list(
    data = eligible, blocks = blocks, audit = audit, counts = counts,
    scope = scope, label = season_label(scope), complete_only = isTRUE(complete_only),
    note = paste(
      "Seasonal filtering reduces mixing of the annual climate cycle; it does not make daily observations independent.",
      "Missing values and partial edge seasons are excluded as whole blocks when complete_only is TRUE."
    )
  )
}

season_model_values <- function(x, dist, positive_only = TRUE) {
  if (!all(is.finite(x))) stop("The inference sample contains nonfinite observations.")
  if (dist != "Normal") {
    if (any(x < 0)) stop("This positive-support model cannot be fitted to negative observations.")
    if (any(x == 0) && !isTRUE(positive_only)) {
      stop("Enable positive-only fitting for the selected positive-support model.")
    }
    if (isTRUE(positive_only)) x <- x[x > 0]
  }
  if (length(x) < 5L || !is.finite(stats::sd(x)) || stats::sd(x) <= 0) {
    stop("At least five nonconstant eligible observations are required.")
  }
  x
}

season_block_bootstrap <- function(d, dist, scope = "all", level = 0.95,
                                   B = 199L, seed = 3409L,
                                   positive_only = TRUE, progress = NULL) {
  scope <- match.arg(scope, c("all", "wet", "dry"))
  dist <- match.arg(dist, c("Normal", "Gamma", "Weibull", "Exponential"))
  if (length(level) != 1L || !is.finite(level) || level <= 0 || level >= 1) {
    stop("Confidence level must be strictly between zero and one.")
  }
  if (length(B) != 1L || !is.finite(B) || B < 39L || B > 9999L || B != floor(B)) {
    stop("B must be an integer from 39 to 9999.")
  }
  if (length(seed) != 1L || !is.finite(seed) || abs(seed) > .Machine$integer.max || seed != floor(seed)) {
    stop("Use a single finite integer random seed.")
  }
  if (!is.null(progress) && !is.function(progress)) stop("progress must be a function or NULL.")
  if (!exists("fit_mle", mode = "function")) stop("The application's fit_mle function must be loaded first.")
  B <- as.integer(B)
  sample <- seasonal_sample(d, scope = scope, complete_only = TRUE)
  m <- length(sample$blocks)
  if (m < 10L) stop("At least 10 complete calendar/season-year blocks are required for block-bootstrap inference.")
  block_values <- lapply(sample$blocks, function(z) z$Value)
  parent <- sample$data$Value
  x <- season_model_values(parent, dist, positive_only)
  point_fit <- fit_mle(x, dist)
  k <- length(point_fit$p)
  draws <- matrix(NA_real_, nrow = B, ncol = k, dimnames = list(NULL, names(point_fit$p)))
  n_parent <- n_model <- integer(B)
  zero_fractions <- rep(NA_real_, B)
  failures <- rep(NA_character_, B)

  # Reproducible results without changing the caller's random-number stream.
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) old_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    if (had_seed) assign(".Random.seed", old_seed, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(list = ".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)
  set.seed(as.integer(seed))
  if (!is.null(progress)) progress(0L, B)
  for (b in seq_len(B)) {
    chosen <- sample.int(m, size = m, replace = TRUE)
    # Zero days stay in the resampled blocks. Conditional-positive selection is
    # applied only after an entire bootstrap daily sequence has been assembled.
    xb_parent <- unlist(block_values[chosen], use.names = FALSE)
    n_parent[b] <- length(xb_parent)
    zero_fractions[b] <- mean(xb_parent == 0)
    ans <- tryCatch({
      xb <- season_model_values(xb_parent, dist, positive_only)
      n_model[b] <- length(xb)
      fb <- fit_mle(xb, dist)
      if (length(fb$p) != k || any(!is.finite(fb$p))) stop("A bootstrap fit returned invalid parameters.")
      as.numeric(fb$p)
    }, error = function(e) {
      failures[b] <<- conditionMessage(e)
      rep(NA_real_, k)
    })
    draws[b, ] <- ans
    if (!is.null(progress)) progress(b, B)
  }
  success <- apply(draws, 1L, function(z) all(is.finite(z)))
  n_success <- sum(success)
  required <- max(30L, ceiling(0.9 * B))
  reliable <- n_success >= required
  probs <- c((1 - level) / 2, (1 + level) / 2)
  intervals <- data.frame(
    Parameter = names(point_fit$p),
    Estimate = as.numeric(point_fit$p),
    Bootstrap.SE = rep(NA_real_, k),
    Bootstrap.lower = rep(NA_real_, k),
    Bootstrap.upper = rep(NA_real_, k),
    stringsAsFactors = FALSE
  )
  if (reliable) {
    intervals$Bootstrap.SE <- apply(draws[success, , drop = FALSE], 2L, stats::sd)
    limits <- apply(draws[success, , drop = FALSE], 2L, stats::quantile, probs = probs, names = FALSE, type = 7)
    intervals$Bootstrap.lower <- limits[1L, ]
    intervals$Bootstrap.upper <- limits[2L, ]
  }
  notes <- c(
    "Percentile intervals resample whole calendar/season-year blocks and refit the same marginal MLE.",
    "Within-block daily dependence and zero-day sequences are retained; blocks are assumed approximately independent and exchangeable.",
    "Long-term trends, changing climate regimes and dependence between years are not corrected by this bootstrap."
  )
  if (m < 30L) notes <- c(notes, "Fewer than 30 complete blocks: uncertainty estimates may be unstable.")
  if (B < 999L) notes <- c(notes, "Use at least 999 resamples and inspect stability across seeds before reporting final tail intervals.")
  if (!reliable) notes <- c(notes, sprintf("Only %d/%d fits succeeded; intervals withheld (at least %d successes required).", n_success, B, required))
  if (sum(!success) > 0L) notes <- c(notes, "Failed replicates are counted explicitly; inspect failure reasons before interpreting the intervals.")
  block_summary <- do.call(rbind, lapply(sample$blocks, function(z) data.frame(
    BlockYear = z$BlockYear[1], Days = nrow(z), Mean = mean(z$Value),
    Zero.fraction = mean(z$Value == 0), Maximum = max(z$Value),
    stringsAsFactors = FALSE
  )))
  rownames(block_summary) <- NULL
  zero_ci <- stats::quantile(zero_fractions, probs = probs, names = FALSE, type = 7)
  list(
    estimates = point_fit$p, fit = point_fit, intervals = intervals,
    draws = draws, successes = n_success, failures = sum(!success),
    failure_reasons = sort(table(failures[!is.na(failures)]), decreasing = TRUE),
    valid_intervals = reliable, B = B, seed = as.integer(seed), level = level,
    block_count = m, block_summary = block_summary, sample = sample,
    parent_n = length(parent), model_n = length(x),
    bootstrap_parent_n = n_parent, bootstrap_model_n = n_model,
    zero_fraction = c(Estimate = mean(parent == 0), Lower = zero_ci[1], Upper = zero_ci[2]),
    notes = notes,
    method = "Percentile bootstrap of complete calendar/season-year clusters"
  )
}

# 3. Residual diagnostics -----------------------------------------------

# Residual diagnostics preserve calendar dates and season-year membership.
# They diagnose adequacy; they do not establish independence or prove a model.

diagnostic_residuals <- function(parent, fitted, fit, rainfall = FALSE, seed = 3409L) {
  mixed <- isTRUE(rainfall) && fit$dist != "Normal"
  d <- if (mixed) parent else fitted
  d <- d[order(d$Date), , drop = FALSE]
  if (!nrow(d)) stop("No observations available for residual diagnostics.")
  zero_mass <- if (mixed) mean(d$Value == 0) else 0
  u <- cdf_fun(d$Value, fit)
  if (mixed) {
    u <- zero_mass + (1 - zero_mass) * u
    zeros <- which(d$Value == 0)
    if (length(zeros)) {
      had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
      if (had_seed) old_seed <- get(".Random.seed", envir = .GlobalEnv)
      on.exit({
        if (had_seed) assign(".Random.seed", old_seed, envir = .GlobalEnv)
        else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
          rm(".Random.seed", envir = .GlobalEnv)
      }, add = TRUE)
      set.seed(as.integer(seed))
      u[zeros] <- runif(length(zeros), min = 0, max = zero_mass)
    }
  }
  clipped <- sum(u <= 1e-10 | u >= 1 - 1e-10)
  d$PIT <- pmin(1 - 1e-10, pmax(1e-10, u))
  d$Residual <- qnorm(d$PIT)
  list(
    data = d, mixed = mixed, zero_mass = zero_mass, clipped = clipped,
    method = if (mixed)
      paste0("All-day rainfall mixture: observed zero mass plus fitted positive distribution; zero-day PIT values randomized with seed ", seed, ".")
    else "Continuous fitted distribution: residual = qnorm(F_hat(x)); observations retain their actual dates."
  )
}

calendar_correlation <- function(d, column = "Residual", lag_max = 30L) {
  d <- d[order(d$Date), , drop = FALSE]
  if (anyDuplicated(d$Date)) stop("Calendar correlation requires unique dates.")
  x <- d[[column]]
  if (!is.numeric(x)) stop("Correlation column must be numeric.")
  block <- if ("BlockYear" %in% names(d)) d$BlockYear else format(d$Date, "%Y")
  out <- lapply(seq_len(as.integer(lag_max)), function(k) {
    j <- match(d$Date + k, d$Date)
    valid <- !is.na(j)
    valid[valid] <- is.finite(x[valid]) & is.finite(x[j[valid]]) &
      block[valid] == block[j[valid]]
    n <- sum(valid)
    value <- if (n >= 3L && sd(x[valid]) > 0 && sd(x[j[valid]]) > 0)
      cor(x[valid], x[j[valid]]) else NA_real_
    data.frame(Lag_days = k, Correlation = value, Pairs = n)
  })
  do.call(rbind, out)
}

climate_rationale <- function(variable, distribution, scope) {
  if (grepl("precipitation", variable, ignore.case = TRUE)) {
    candidate <- "Gamma for strictly positive daily precipitation amounts, with a separate observed probability of zero rainfall."
    reason <- paste(
      "Rainfall is nonnegative and its positive amounts are often right-skewed.",
      "Moisture-budget, storm-accumulation and event-count mechanisms can produce gamma-like daily distributions.",
      "Shape and rate can adapt the light-rain and upper-tail behavior."
    )
    limit <- paste(
      "Gamma is a candidate, not a universal law. Check the upper Q-Q tail and wet/dry-season differences.",
      "A positive-amount fit alone does not model the frequency of dry days or the sequence of wet and dry spells."
    )
    citation <- "Martinez-Villalobos & Neelin (2019), Why Do Precipitation Intensities Tend to Follow Gamma Distributions?"
    url <- "https://doi.org/10.1175/JAS-D-18-0343.1"
    mismatch <- if (distribution == "Normal")
      "Normal permits negative rainfall; use it only as an exploratory comparison, and inspect its negative probability mass."
    else if (distribution != "Gamma")
      "This alternative must earn its place through physical support and diagnostics; an AIC ranking alone is insufficient."
    else "The selected Gamma model matches this working rationale."
  } else if (grepl("temperature", variable, ignore.case = TRUE)) {
    candidate <- "Normal as a working approximation to the central distribution of daily mean temperature within a season."
    reason <- paste(
      "Temperature fluctuates around a seasonally changing central level.",
      "Weather-generation research models temperature conditional on seasonal and precipitation-related structure.",
      "A roughly symmetric within-season distribution motivates checking a Gaussian approximation."
    )
    limit <- paste(
      "A six-month season can still contain a changing mean and variance; inspect monthly residuals and year-to-year drift.",
      "The GLDAS variable is daily mean near-surface temperature. This model does not represent daily maximum heat or annual extremes."
    )
    citation <- "Richardson (1981), Stochastic simulation of daily precipitation, temperature, and solar radiation."
    url <- "https://doi.org/10.1029/WR017i001p00182"
    mismatch <- if (distribution != "Normal")
      "Positive-support models depend on the arbitrary Celsius zero and are not the preferred physical model for temperature."
    else "Normal remains a hypothesis to test, especially in the tails."
  } else {
    candidate <- "Weibull as an empirical candidate for nonnegative daily mean wind speed."
    reason <- paste(
      "Wind speed is nonnegative and often positively skewed.",
      "The Weibull shape parameter controls concentration and skewness while the scale controls speed magnitude.",
      "Its use for wind-frequency distributions has a long meteorological literature."
    )
    limit <- paste(
      "Daily averaging, terrain and changing circulation can alter the distribution.",
      "This gridded daily mean series is not a gust record; a Weibull fit does not validate cyclone-gust risk estimates."
    )
    citation <- "Justus, Hargraves, Mikhail & Graber (1978), Methods for Estimating Wind Speed Frequency Distributions."
    url <- "https://doi.org/10.1175/1520-0450(1978)017<0350:MFEWSF>2.0.CO;2"
    mismatch <- if (distribution == "Normal")
      "Normal assigns probability to negative wind speeds; inspect that physical mismatch even if its central fit looks reasonable."
    else if (distribution != "Weibull")
      "Treat this alternative as exploratory and compare its tail behavior on exactly the same sample."
    else "The selected Weibull model matches this working rationale."
  }
  list(candidate = candidate, reason = reason, limit = limit, citation = citation,
       url = url, mismatch = mismatch,
       season = if (scope == "all")
         "All-year pooling is a baseline and mixes seasonal regimes. Compare it with the wet and dry subsets."
       else "Seasonal stratification reduces seasonal mixing; it does not remove serial dependence or all within-season changes.")
}

# 4. Summary cards and responsive plots ---------------------------------

metric_card <- function(label, value, detail, tone='teal') {
  div(class=paste('metric',tone), tags$small(label), strong(value), span(class='metric-detail',detail))
}

# Recheck the two explorer charts when their container changes size.
# This also repairs a fallback width after opening a previously hidden tab.
fill_explorer_card <- function(p) {
  p <- plotly::layout(p, autosize=TRUE)
  p <- plotly::config(p, responsive=TRUE, displaylogo=FALSE)
  htmlwidgets::onRender(p, "
function(el) {
  if (el.manilaResizeObserver) el.manilaResizeObserver.disconnect();
  var resize = function() {
    var w = el.clientWidth, h = el.clientHeight;
    if (!el.isConnected || !el._fullLayout || w <= 0 || h <= 0) return;
    if (Math.abs(el._fullLayout.width - w) < 1 &&
        Math.abs(el._fullLayout.height - h) < 1) return;
    window.Plotly.relayout(el, {width:null, height:null, autosize:true});
  };
  if (window.ResizeObserver) {
    el.manilaResizeObserver = new ResizeObserver(resize);
    el.manilaResizeObserver.observe(el);
  }
  if (typeof el.once === 'function') el.once('plotly_afterplot', resize);
  window.requestAnimationFrame(resize);
}
")
}

# 5. Shiny session, plots, tables and results download ------------------

# Shiny server. Inference uses complete blocks before any positive-only selection.
server <- function(input,output,session) {
  raw <- reactive({
    if (inherits(manila_data,'error')) validate(need(FALSE, conditionMessage(manila_data)))
    manila_data
  })
  output$variable_ui <- renderUI({ d<-raw(); choices<-sort(unique(d$Variable)); selectInput('variable','Climate variable',choices,selected=choices[1]) })
  output$dates_ui <- renderUI({ d<-raw(); r<-range(d$Date); dateRangeInput('dates','Analysis date range',start=r[1],end=r[2],min=r[1],max=r[2]) })
  observeEvent(input$full_period,{r<-range(raw()$Date);updateDateRangeInput(session,'dates',start=r[1],end=r[2])})
  observeEvent(input$last_decade,{r<-range(raw()$Date);updateDateRangeInput(session,'dates',start=max(r[1],as.Date('2000-01-01')),end=r[2])})
  observeEvent(input$variable,{
    if(is.null(input$variable)) return()
    v <- input$variable
    model <- if (grepl('precipitation',v,fixed=TRUE)) 'Gamma' else if (grepl('Wind speed',v,fixed=TRUE)) 'Weibull' else 'Normal'
    updateSelectInput(session,'dist',selected=model)
  })
  selected <- reactive({
    d<-raw(); req(input$variable,input$dates); d<-d[d$Variable==input$variable & d$Date>=input$dates[1] & d$Date<=input$dates[2],]
    validate(need(nrow(d)>0,'No records in the selected date interval.'));d[order(d$Date),]
  })
  ylabel <- reactive({ req(input$variable); input$variable })
  clean <- reactive({d<-selected(); d<-d[is.finite(d$Value),]; validate(need(nrow(d)>0,'No finite observations in the selected period.')); d})
  seasonal <- reactive({
    req(input$scope)
    tryCatch(seasonal_sample(selected(),input$scope,complete_only=TRUE),
      error=function(e) validate(need(FALSE,conditionMessage(e))))
  })
  analysis_days <- reactive({
    z<-seasonal();validate(need(nrow(z$data)>=5,'Choose a date range containing at least one complete season-year.'))
    z$data
  })
  model_data <- reactive({
    d<-analysis_days()
    if(input$dist!='Normal') {
      validate(need(!any(d$Value<0),'Positive-support models cannot be fitted to negative observations.'))
      if(any(d$Value==0)) {
        validate(need(input$positive,'Enable positive-only fitting for this model.'))
        d<-d[d$Value>0, ,drop=FALSE]
      }
    }
    validate(need(nrow(d)>=5,'At least five eligible nonconstant observations are required.'))
    d
  })
  current_key <- reactive({list(variable=input$variable,dates=input$dates,scope=input$scope,
    dist=input$dist,positive=input$positive,level=input$level)})
  fit <- reactive({tryCatch(fit_mle(model_data()$Value,input$dist),error=function(e) validate(need(FALSE,conditionMessage(e))))})
  interval_table <- reactive({
    f<-fit(); level<-input$level/100; se<-sqrt(diag(f$cov)); q<-qnorm((1+level)/2)
    pci<-t(vapply(seq_along(f$p),function(j) profile_ci(f,j,level),numeric(2)))
    data.frame(Parameter=names(f$p),Estimate=as.numeric(f$p),SE=as.numeric(se),Wald.lower=f$p-q*se,Wald.upper=f$p+q*se,Profile.lower=pci[,1],Profile.upper=pci[,2],row.names=NULL)
  })
  output$status <- renderUI({
    if (inherits(manila_data,'error')) {
      div(class='alert alert-warning', strong('Data not loaded. '), conditionMessage(manila_data))
    } else {
      div(class='alert alert-info', 'NASA GLDAS v2.0 via Giovanni | Manila area | 1950-2009 | Three real climate series loaded automatically.')
    }
  })
  fmt <- function(x,digits=2) formatC(x,format='f',digits=digits,big.mark=',')
  color_for <- function(v) if(grepl('precipitation',v)) '#117c9c' else if(grepl('temperature',v)) '#be6237' else '#177c69'
  units_for <- function(v) if(grepl('precipitation',v)) 'mm/day' else if(grepl('temperature',v)) 'deg C' else 'm/s'
  output$metrics <- renderUI({d<-selected();x<-clean()$Value; div(class='metric-grid',
    metric_card('DAILY RECORDS',format(length(x),big.mark=','),paste(format(min(d$Date),'%Y-%m-%d'),'to',format(max(d$Date),'%Y-%m-%d'))),
    metric_card('SELECTED MEAN',fmt(mean(x)),units_for(input$variable),'blue'),
    metric_card('STANDARD DEVIATION',fmt(sd(x)),units_for(input$variable),'orange'),
    metric_card('ZERO DAYS',paste0(fmt(100*mean(x==0),1),'%'),paste(sum(x==0),'of',length(x),'days'),'slate'))})
  output$overview_cards <- renderUI({d<-raw();v<-split(d,d$Variable); div(class='overview-grid',lapply(v,function(z){
    x<-z$Value[is.finite(z$Value)]; nm<-z$Variable[1]; tone<-if(grepl('precipitation',nm)) 'blue' else if(grepl('temperature',nm)) 'orange' else 'teal'
    metric_card(nm, paste(fmt(mean(x)),units_for(nm)),paste('Full-record daily mean |',format(length(x),big.mark=','),'days'),tone)
  }))})
  plot_style <- function(p, x=NULL, y=NULL) {
    plotly::layout(p, paper_bgcolor='#ffffff', plot_bgcolor='#ffffff',
      font=list(family='Arial, sans-serif',color='#223c4b',size=12),
      margin=list(l=70,r=25,b=55,t=30),
      xaxis=list(title=x,gridcolor='#e6eef1',zeroline=FALSE),
      yaxis=list(title=y,gridcolor='#e6eef1',zeroline=FALSE))
  }
  output$timeline <- renderPlotly({
    d<-clean(); req(input$resolution)
    if(input$resolution!='daily') {
      d$Date<-as.Date(format(d$Date,if(input$resolution=='monthly') '%Y-%m-01' else '%Y-01-01'))
      d<-aggregate(Value~Date,d,mean)
    }
    d$hover<-paste0(format(d$Date,'%Y-%m-%d'),'<br>',fmt(d$Value,3),' ',units_for(input$variable))
    p<-plot_ly(d,x=~Date,y=~Value,type='scatter',mode='lines',text=~hover,hoverinfo='text',line=list(color=color_for(input$variable),width=1.6))
    plot_style(p,'Date',units_for(input$variable)) %>%
      layout(margin=list(l=65,r=20,b=50,t=28),
        xaxis=list(type='date',automargin=TRUE,
          rangeslider=list(visible=TRUE,thickness=.10)),
        yaxis=list(automargin=TRUE)) %>% fill_explorer_card()
  })
  output$overview_trends <- renderPlotly({
    d<-raw(); d<-d[is.finite(d$Value),]; d$Year<-as.integer(format(d$Date,'%Y'))
    a<-aggregate(Value~Variable+Year,d,mean); v<-split(a,a$Variable)
    ps<-lapply(v,function(z){nm<-z$Variable[1];z$hover<-paste0(z$Year,'<br>',nm,': ',fmt(z$Value,3));
      plot_style(plot_ly(z,x=~Year,y=~Value,type='scatter',mode='lines+markers',text=~hover,hoverinfo='text',showlegend=FALSE,line=list(color=color_for(nm),width=2),marker=list(size=4)),NULL,units_for(nm))})
    subplot(ps,nrows=length(ps),shareX=TRUE,titleY=TRUE,margin=.065) %>% layout(paper_bgcolor='#ffffff',plot_bgcolor='#ffffff',margin=list(l=75,r=20,t=15,b=45)) %>% config(displaylogo=FALSE)
  })
  output$calendar <- renderPlotly({
    d<-clean();d$Year<-as.integer(format(d$Date,'%Y'));d$Month<-as.integer(format(d$Date,'%m'))
    a<-aggregate(Value~Year+Month,d,mean);years<-seq(min(a$Year),max(a$Year));z<-matrix(NA_real_,nrow=length(years),ncol=12)
    z[cbind(match(a$Year,years),a$Month)]<-a$Value
    p<-plot_ly(x=month.abb,y=years,z=z,type='heatmap',
      colorscale=list(list(0,'#eaf4f3'),list(.45,'#59a7a7'),list(1,'#123e58')),
      colorbar=list(title=list(text=units_for(input$variable)),
        thickness=14,len=.85,x=1.01,xpad=8,outlinewidth=0),
      hoverongaps=FALSE,
      hovertemplate='%{y} %{x}<br>Mean: %{z:.3f}<extra></extra>')
    plot_style(p,'Month','Year') %>%
      layout(margin=list(l=60,r=65,b=45,t=25),
        xaxis=list(automargin=TRUE),yaxis=list(automargin=TRUE)) %>%
      fill_explorer_card()
  })
  output$fit_cards <- renderUI({f<-fit();div(class='overview-grid',metric_card('FITTED SAMPLE',format(f$n,big.mark=','),f$dist),metric_card('LOG-LIKELIHOOD',fmt(f$ll),'At the estimated parameters','blue'),metric_card('MAX ABSOLUTE SCORE',format(max(abs(f$score)),scientific=TRUE,digits=3),'Closer to zero indicates a score root','orange'))})
  output$audit <- renderTable({
    d<-raw(); a<-do.call(rbind,lapply(split(d,d$Variable),function(v){
      v<-v[is.finite(v$Value),]; if(!nrow(v))return(NULL)
      r<-range(v$Date); full<-as.integer(diff(r))+1; days<-length(unique(v$Date)); anniversary<-end50(r[1])
      data.frame(Variable=v$Variable[1],Start=as.character(r[1]),End=as.character(r[2]),Daily.n=days,Missing.days=full-days,
                 Check=if(r[2]>=anniversary && days>=18250 && full==days) 'PASS' else 'CHECK',stringsAsFactors=FALSE)
    }));a
  },striped=TRUE,spacing='s')
  output$audit_total <- renderText({
    d<-raw(); vars<-split(d,d$Variable); complete<-lapply(vars,function(v) sort(unique(v$Date[is.finite(v$Value)])))
    longest<-function(x){if(!length(x))return(0L); max(tabulate(cumsum(c(TRUE,diff(as.numeric(x))!=1))))}
    eligible<-sum(vapply(complete,function(x) { if(!length(x))return(FALSE); r<-range(x); length(x)>=18250 && longest(x)==length(x) && r[2]>=end50(r[1]) },logical(1)))
    shared<-if(length(complete)>=3) {
      # Shared dates for all bundled variables; stricter than the minimum three.
      length(Reduce(intersect,lapply(complete,as.numeric)))
    } else 0L
    paste('Variables with a complete series of at least 50 years:',eligible,'of',length(vars),
          '| Dates shared by all variables:',shared,'| Minimum required: 3 distinct variables.')
  })
  output$summary <- renderTable({d<-selected();x<-clean()$Value;data.frame(Statistic=c('Finite days','Missing / invalid rows','Mean','SD','Minimum','Median','Maximum'),Value=c(length(x),sum(!is.finite(d$Value)),mean(x),sd(x),min(x),median(x),max(x)))},digits=5)
  output$hist <- renderPlot({par(bg="white",fg="#355161",col.axis="#355161",col.lab="#223c4b",family="sans",las=1,bty="l",mar=c(4.5,4.6,1.2,1));x<-clean()$Value;hist(x,breaks=input$bins,col='#72b5b4',border='white',main='',xlab=ylabel())})
  output$season <- renderPlot({par(bg="white",fg="#355161",col.axis="#355161",col.lab="#223c4b",family="sans",las=1,bty="l",mar=c(4.5,4.6,1.2,1));d<-clean();m<-factor(as.integer(format(d$Date,'%m')),levels=1:12,labels=month.abb);boxplot(d$Value~m,col='#c1dedb',las=2,xlab='Month',ylab=ylabel(),outline=FALSE)})
  output$preview <- renderTable({head(selected(),12)},digits=6)
  output$formula <- renderText({model_formula(input$dist)})
  output$estimates <- renderTable({f<-fit();data.frame(Parameter=names(f$p),MLE=as.numeric(f$p),Score.at.MLE=as.numeric(f$score))},digits=8)
  output$fit_summary <- renderText({f<-fit();x<-analysis_days()$Value;paste('Model:',f$dist,'\nLog-likelihood:',format(f$ll,digits=10),'\nFitted observations:',f$n,'\nExcluded finite observations:',length(x)-f$n,'\nZero observations:',sum(x==0),'\nScope:',if(length(x)>f$n) 'Conditional on positive values' else 'All finite selected values','\nZero-day fraction (all finite days):',format(mean(x==0),digits=5))})
  output$density <- renderPlot({par(bg="white",fg="#355161",col.axis="#355161",col.lab="#223c4b",family="sans",las=1,bty="l",mar=c(4.5,4.6,1.2,1));f<-fit();hist(f$x,breaks=input$bins,probability=TRUE,col='#b7d7d3',border='white',main='',xlab=ylabel()); xx<-seq(min(f$x),max(f$x),length.out=400);lines(xx,density_fun(xx,f),col='#a04d25',lwd=3);legend('topright',legend=f$dist,col='#a04d25',lwd=3,bty='n')})
  output$scores <- renderPlot({par(bg="white",fg="#355161",col.axis="#355161",col.lab="#223c4b",family="sans",las=1,bty="l",mar=c(4.5,4.6,1.2,1));f<-fit();par(mfrow=c(1,length(f$p)),mar=c(4.5,4.5,2,1)); for(j in seq_along(f$p)){
    se<-sqrt(f$cov[j,j])/f$jac[j];zz<-seq(f$z[j]-4*se,f$z[j]+4*se,length.out=100)
    pp<-vapply(zz,function(v){z<-f$z;z[j]<-v;f$from_z(z)[j]},numeric(1)); ss<-vapply(zz,function(v){z<-f$z;z[j]<-v;score(f$from_z(z),f$x,f$dist)[j]},numeric(1));plot(pp,ss,type='l',col='#176e69',lwd=2,xlab=names(f$p)[j],ylab='Score');abline(h=0,lty=2);abline(v=f$p[j],col='#b45331',lty=2);points(f$p[j],f$score[j],pch=19,col='#b45331')
  }})
  likelihood_grid <- reactive({f<-fit(); se<-sqrt(diag(f$cov))/f$jac
    z1<-seq(f$z[1]-4*se[1],f$z[1]+4*se[1],length.out=41)
    x1<-vapply(z1,function(v){z<-f$z;z[1]<-v;f$from_z(z)[1]},numeric(1))
    if(length(f$p)==1) return(list(x=x1,ll=vapply(z1,function(v) f$llz(v)-f$ll,numeric(1))))
    z2<-seq(f$z[2]-4*se[2],f$z[2]+4*se[2],length.out=41)
    x2<-vapply(z2,function(v){z<-f$z;z[2]<-v;f$from_z(z)[2]},numeric(1))
    ll<-outer(z1,z2,Vectorize(function(a,b) f$llz(c(a,b))-f$ll))
    list(x=x1,y=x2,ll=ll)
  })
  output$landscape <- renderPlotly({
    f<-fit();g<-likelihood_grid();level<-input$level/100;req(input$surface_mode)
    if(length(f$p)==1) {
      p<-plot_ly(x=g$x,y=g$ll,type='scatter',mode='lines',line=list(color='#117c9c',width=3),name='Relative log-likelihood') %>% add_trace(x=f$p[1],y=0,type='scatter',mode='markers',name='MLE',marker=list(color='#e07c40',size=11),inherit=FALSE)
      return(plot_style(p,names(f$p)[1],'Relative log-likelihood') %>% layout(shapes=list(list(type='line',x0=min(g$x),x1=max(g$x),y0=-qchisq(level,1)/2,y1=-qchisq(level,1)/2,line=list(dash='dash',color='#be6237')))) %>% config(displaylogo=FALSE))
    }
    z<-t(g$ll)
    if(input$surface_mode=='surface') {
      p<-plot_ly(x=g$x,y=g$y,z=z,type='surface',colorscale='Viridis',colorbar=list(title='Relative LL')) %>% add_trace(x=f$p[1],y=f$p[2],z=0,type='scatter3d',mode='markers',name='MLE',marker=list(color='#ff9b52',size=6),inherit=FALSE)
      return(p %>% layout(scene=list(xaxis=list(title=names(f$p)[1]),yaxis=list(title=names(f$p)[2]),zaxis=list(title='Relative LL')),margin=list(l=0,r=0,t=10,b=0)) %>% config(displaylogo=FALSE))
    }
    p<-plot_ly(x=g$x,y=g$y,z=z,type='contour',colorscale='Viridis',colorbar=list(title='Relative LL'),contours=list(coloring='heatmap'),hovertemplate='x: %{x:.5f}<br>y: %{y:.5f}<br>Relative LL: %{z:.3f}<extra></extra>')
    # Add exact joint LR contour levels using the same calculated surface.
    for(prob in unique(c(.5,level))) {
      cl<-contourLines(g$x,g$y,g$ll,levels=-qchisq(prob,2)/2)
      for(i in seq_along(cl)) p<-add_trace(p,x=cl[[i]]$x,y=cl[[i]]$y,type='scatter',mode='lines',name=paste0(round(prob*100),'% joint region'),showlegend=(i==1),line=list(color='#ffffff',width=2,dash=if(prob==.5) 'dot' else 'solid'),hoverinfo='name',inherit=FALSE)
    }
    p<-add_trace(p,x=f$p[1],y=f$p[2],type='scatter',mode='markers',name='MLE',marker=list(color='#ff9b52',size=12,line=list(color='#ffffff',width=1)),inherit=FALSE)
    plot_style(p,names(f$p)[1],names(f$p)[2]) %>% config(displaylogo=FALSE)
  })
  output$profiles <- renderPlot({par(bg="white",fg="#355161",col.axis="#355161",col.lab="#223c4b",family="sans",las=1,bty="l",mar=c(4.5,4.6,1.2,1));f<-fit();ci<-interval_table();par(mfrow=c(1,length(f$p)),mar=c(4.5,4.5,2,1));for(j in seq_along(f$p)){
    se<-sqrt(f$cov[j,j])/f$jac[j];center<-f$z[j];ends<-c(ci$Profile.lower[j],ci$Profile.upper[j]); zr<-center+c(-4,4)*se
    for(e in ends[is.finite(ends)]){p<-f$p;p[j]<-e;zr<-range(zr,f$to_z(p)[j])};zz<-seq(zr[1],zr[2],length.out=61)
    pp<-vapply(zz,function(v){z<-f$z;z[j]<-v;f$from_z(z)[j]},numeric(1));ll<-vapply(zz,function(v)profile_at(f,j,v)-f$ll,numeric(1));plot(pp,ll,type='l',lwd=2,col='#176e69',xlab=names(f$p)[j],ylab='Relative profile log-likelihood');abline(h=-qchisq(input$level/100,1)/2,lty=2);abline(v=ends[is.finite(ends)],lty=2,col='#b45331');abline(v=f$p[j],col='#176e69',lty=3)
  }})
  output$expected <- renderTable({fit()$expected},rownames=TRUE,digits=6)
  output$observed <- renderTable({fit()$observed},rownames=TRUE,digits=6)
  output$covariance <- renderTable({fit()$cov},rownames=TRUE,digits=8)
  output$intervals <- renderTable({interval_table()},digits=6)
  output$ci_plot <- renderPlot({par(bg="white",fg="#355161",col.axis="#355161",col.lab="#223c4b",family="sans",las=1,bty="l",mar=c(4.5,4.6,1.2,1));d<-interval_table();par(mfrow=c(nrow(d),1),mar=c(3,5,1,1));for(i in seq_len(nrow(d))){
    a<-as.numeric(unlist(d[i,c('Wald.lower','Wald.upper','Profile.lower','Profile.upper')],use.names=FALSE));r<-range(c(a,d$Estimate[i]),finite=TRUE);pad<-max(diff(r)*.12,1e-10)
    plot(NA,xlim=r+c(-pad,pad),ylim=c(.5,2.5),yaxt='n',xlab=d$Parameter[i],ylab='',bty='n');axis(2,at=c(1,2),labels=c('Profile','Wald'),las=1,tick=FALSE)
    if(all(is.finite(a[1:2]))) segments(a[1],2,a[2],2,lwd=4,col='#117c9c');if(all(is.finite(a[3:4]))) segments(a[3],1,a[4],1,lwd=4,col='#177c69');points(rep(d$Estimate[i],2),1:2,pch=19,col='#be6237')
  }})
  # Compare eligible candidates on one shared sample; never select a model here.
  comparison <- reactive({
    x<-model_data()$Value
    candidates<-if(all(x>0)) c('Normal','Gamma','Weibull','Exponential') else 'Normal'
    rows<-lapply(candidates,function(model) tryCatch({
      f<-fit_mle(x,model); k<-length(f$p)
      data.frame(Model=model,N=f$n,AIC=2*k-2*f$ll,
        BIC=log(f$n)*k-2*f$ll,Status='OK')
    },error=function(e) data.frame(Model=model,N=length(x),
      AIC=NA_real_,BIC=NA_real_,Status=conditionMessage(e))))
    tab<-do.call(rbind,rows)
    list(table=tab[order(tab$AIC,na.last=TRUE),])
  })
  output$compare_result <- renderUI({
    tab<-comparison()$table
    tagList(
      if(nrow(tab)==1) p(class='panel-sub',
        'Only Normal is eligible on this exact sample. Positive-support candidates require strictly positive values.'),
      tableOutput('comparison_table'))
  })
  output$comparison_table <- renderTable({comparison()$table},
    digits=2,striped=TRUE,spacing='s')
  output$qq <- renderPlotly({
    f<-fit();q<-quantile_fun(ppoints(f$n),f);obs<-sort(f$x)
    p<-plot_ly(x=q,y=obs,type='scattergl',mode='markers',name='Observed quantiles',
      marker=list(size=3,color='#277e85',opacity=.6),hovertemplate='Model: %{x:.3f}<br>Observed: %{y:.3f}<extra></extra>')
    p<-add_trace(p,x=range(c(q,obs)),y=range(c(q,obs)),type='scatter',mode='lines',
      name='Equality',line=list(color='#b45331',dash='dash'),inherit=FALSE)
    plot_style(p,'Theoretical quantiles','Observed quantiles') %>% config(displaylogo=FALSE)
  })
  # CDF controls change the display only: the fitted model and inference sample
  # are shared with the MLE, Q-Q, comparison and interval calculations.
  cdf_series <- reactive({
    f<-fit()
    is_rain<-grepl('precipitation',input$variable,fixed=TRUE)
    show_all<-is_rain && f$dist!='Normal' && identical(input$cdf_view,'all')
    if(!show_all) {
      x<-sort(unique(f$x))
      return(list(mode='fitted',sample_n=f$n,zero_mass=0,
        empirical_x=x,empirical_y=ecdf(f$x)(x),
        fitted_x=x,fitted_y=cdf_fun(x,f)))
    }
    parent<-analysis_days()$Value
    p0<-mean(parent==0)
    positive<-sort(unique(parent[parent>0]))
    left<- -max(positive)*.015
    # Include both sides of the zero jump in the observed and fitted curves.
    empirical_x<-c(left,0,0,positive)
    empirical_y<-c(0,0,p0,ecdf(parent)(positive))
    grid<-sort(unique(c(seq(0,max(positive),length.out=700)[-1],
      quantile_fun(seq(.0001,.9999,length.out=400),f))))
    grid<-grid[is.finite(grid) & grid>0 & grid<=max(positive)]
    list(mode='all',sample_n=length(parent),zero_mass=p0,
      empirical_x=empirical_x,empirical_y=empirical_y,
      fitted_x=c(left,0,0,grid),
      fitted_y=c(0,0,p0,p0+(1-p0)*cdf_fun(grid,f)))
  })
  output$cdf_note <- renderUI({
    d<-cdf_series()
    note<-if(d$mode=='all') {
      paste0('All ',format(d$sample_n,big.mark=','),
        ' days in the complete inference blocks. Zero-day frequency: ',
        sprintf('%.1f%%',100*d$zero_mass),
        '. The positive model is unchanged.')
    } else {
      paste0('Both curves use the ',format(d$sample_n,big.mark=','),
        ' observations used by the fitted model.')
    }
    p(class='panel-sub',note)
  })
  output$cdf <- renderPlotly({
    d<-cdf_series()
    p<-plot_ly(x=d$empirical_x,y=d$empirical_y,type='scatter',mode='lines',
      name='Empirical',line=list(color='#177c69',shape='hv'))
    p<-add_trace(p,x=d$fitted_x,y=d$fitted_y,type='scatter',mode='lines',
      name=if(d$mode=='all') 'Zero mass + positive model' else 'Fitted',
      line=list(color='#b45331',shape='linear'),inherit=FALSE)
    plot_style(p,ylabel(),'Cumulative probability') %>% config(displaylogo=FALSE)
  })
  output$sample_notice <- renderUI({
    z<-seasonal();div(class='alert alert-info',strong(paste0('Inference: ',z$label,'. ')),
      paste(format(z$counts$retained_days,big.mark=','),'daily values in',z$counts$complete_blocks,
        'complete blocks before positive-only exclusions. Explorer charts retain all selected dates.'))
  })
  rationale_data <- reactive({
    req(input$variable,input$dist,input$scope)
    climate_rationale(input$variable,input$dist,input$scope)
  })
  output$rationale <- renderUI({r<-rationale_data();tagList(
    h4(r$candidate),p(r$reason),p(r$mismatch),p(r$limit),p(r$season),
    a(r$citation,href=r$url,target='_blank',rel='noopener'))})
  output$rationale_short <- renderUI({r<-rationale_data();div(class='alert alert-info',r$mismatch,' See Study design for the rationale and limitations.')})
  output$sample_counts <- renderTable({z<-seasonal();data.frame(
    Item=c('Selected daily rows','Days in chosen calendar subset','Days retained in complete blocks',
      'Complete blocks','Incomplete/partial blocks','Finite days excluded with incomplete blocks','Rows used by the fitted model'),
    Count=c(z$counts$input_days,z$counts$season_days,z$counts$retained_days,z$counts$complete_blocks,
      z$counts$incomplete_blocks,z$counts$valid_days_in_incomplete_blocks,nrow(model_data())))})
  output$season_audit <- renderTable({seasonal()$audit},striped=TRUE,spacing='s')
  output$asymmetry <- renderTable({d<-interval_table();data.frame(
    Parameter=d$Parameter,Lower.distance=d$Estimate-d$Profile.lower,
    Upper.distance=d$Profile.upper-d$Estimate,
    Upper.over.lower=(d$Profile.upper-d$Estimate)/(d$Estimate-d$Profile.lower),
    Profile.width=d$Profile.upper-d$Profile.lower,Wald.width=d$Wald.upper-d$Wald.lower)},digits=5)

  bootstrap_run <- eventReactive(input$bootstrap,{
    req(input$bootstrap>0)
    key<-current_key();B<-as.integer(input$boot_B);seed<-input$boot_seed
    ans<-tryCatch(withProgress(message='Resampling complete season-years',value=0,{
      season_block_bootstrap(selected(),input$dist,input$scope,level=input$level/100,
        B=B,seed=seed,positive_only=input$positive,
        progress=function(done,total) setProgress(value=done/total,detail=paste(done,'of',total,'fits')))
    }),error=function(e)e)
    list(result=ans,key=key,B=B,seed=seed)
  },ignoreInit=FALSE)
  current_bootstrap <- reactive({
    req(input$bootstrap>0);b<-bootstrap_run()
    validate(need(identical(b$key,current_key()) && identical(b$B,as.integer(input$boot_B)) && identical(b$seed,input$boot_seed),
      'Selection changed. Run the bootstrap again before interpreting or exporting it.'))
    validate(need(!inherits(b$result,'error'),if(inherits(b$result,'error')) conditionMessage(b$result) else 'Bootstrap failed.'))
    b$result
  })
  bootstrap_table <- reactive({
    b<-current_bootstrap();d<-interval_table();j<-match(d$Parameter,b$intervals$Parameter)
    d$Block.SE<-b$intervals$Bootstrap.SE[j]
    d$Block.lower<-b$intervals$Bootstrap.lower[j]
    d$Block.upper<-b$intervals$Bootstrap.upper[j]
    d$Block.SE.over.iid.SE<-d$Block.SE/d$SE
    d
  })
  output$bootstrap_result <- renderUI({
    if(is.null(input$bootstrap)||input$bootstrap==0) return(p('Choose the number of resamples and run the season-year bootstrap from the sidebar.'))
    b<-current_bootstrap();tagList(
      p(strong(paste(b$successes,'/',b$B,'successful fits; ',b$block_count,'complete blocks; seed',b$seed))),
      tableOutput('bootstrap_intervals'),
      if(grepl('precipitation',input$variable)) p(paste('Observed zero-day probability:',format(b$zero_fraction[1],digits=4),
        '; block-bootstrap interval:',paste(format(b$zero_fraction[2:3],digits=4),collapse=' to '))),
      p(paste(b$notes,collapse=' ')),
      if(b$failures>0) tableOutput('bootstrap_failures'))
  })
  output$bootstrap_intervals <- renderTable({bootstrap_table()},digits=5)
  output$bootstrap_failures <- renderTable({as.data.frame(current_bootstrap()$failure_reasons)})

  residual_info <- reactive({diagnostic_residuals(analysis_days(),model_data(),fit(),
    rainfall=grepl('precipitation',input$variable),seed=3409)})
  output$residual_timeline <- renderPlotly({d<-residual_info()$data
    p<-plot_ly(d,x=~Date,y=~Residual,type='scattergl',mode='markers',marker=list(color='#177c69',size=3,opacity=.55),
      hovertemplate='%{x}<br>Residual: %{y:.3f}<extra></extra>')
    plot_style(p,'Date','Normal quantile residual') %>% layout(shapes=list(list(type='line',x0=min(d$Date),x1=max(d$Date),y0=0,y1=0,line=list(color='#b45331',dash='dash')))) %>% config(displaylogo=FALSE)
  })
  output$residual_acf <- renderPlotly({a<-calendar_correlation(residual_info()$data,lag_max=30)
    plot_style(plot_ly(a,x=~Lag_days,y=~Correlation,type='bar',text=~paste('Valid pairs:',Pairs),marker=list(color='#117c9c'),
      hovertemplate='Lag: %{x} days<br>Correlation: %{y:.3f}<br>%{text}<extra></extra>'),'Exact calendar lag (days)','Pairwise residual correlation') %>% config(displaylogo=FALSE)
  })
  # One portable results CSV; keep one row per estimated parameter.
  results_table <- reactive({
    f <- fit()
    d <- interval_table()
    parent <- analysis_days()$Value
    d$Variable <- input$variable
    d$Units <- units_for(input$variable)
    d$Distribution <- f$dist
    d$Season <- input$scope
    d$Start <- as.character(input$dates[1])
    d$End <- as.character(input$dates[2])
    d$Complete_blocks <- seasonal()$counts$complete_blocks
    d$Parent_days <- length(parent)
    d$N <- f$n
    d$Excluded_days <- length(parent) - f$n
    d$Positive_only_enabled <- input$positive
    d$Zero_fraction <- mean(parent == 0)
    d$LogLikelihood <- f$ll
    d$AIC <- -2*f$ll + 2*length(f$p)
    d$BIC <- -2*f$ll + log(f$n)*length(f$p)
    d$Confidence <- input$level/100
    d$Source <- 'NASA Giovanni GLDAS_CLSM025_D v2.0'
    d$Country <- 'Philippines'
    d$StudyArea <- 'Manila'

    # Do not run the bootstrap merely to export the ordinary MLE results.
    # Empty fields explicitly indicate absent or unavailable bootstrap estimates.
    d$Block.SE <- NA_real_
    d$Block.lower <- NA_real_
    d$Block.upper <- NA_real_
    d$Block.SE.over.iid.SE <- NA_real_
    d$Bootstrap.B <- NA_integer_
    d$Bootstrap.Seed <- NA_integer_
    d$Bootstrap.Successes <- NA_integer_
    d$Bootstrap.Failures <- NA_integer_
    d$Bootstrap.Zero.lower <- NA_real_
    d$Bootstrap.Zero.upper <- NA_real_
    d$Bootstrap.status <- 'Not run'

    if (!is.null(input$bootstrap) && input$bootstrap > 0) {
      # current_bootstrap checks the fitted sample, level, seed and B.
      # Stale or failed runs must not prevent an ordinary MLE download.
      b <- tryCatch(current_bootstrap(), error = function(e) e)
      if (inherits(b, 'error')) {
        d$Bootstrap.status <- paste('Unavailable:', conditionMessage(b))
      } else {
        j <- match(d$Parameter, b$intervals$Parameter)
        d$Block.SE <- b$intervals$Bootstrap.SE[j]
        d$Block.lower <- b$intervals$Bootstrap.lower[j]
        d$Block.upper <- b$intervals$Bootstrap.upper[j]
        d$Block.SE.over.iid.SE <- d$Block.SE/d$SE
        d$Bootstrap.B <- b$B
        d$Bootstrap.Seed <- b$seed
        d$Bootstrap.Successes <- b$successes
        d$Bootstrap.Failures <- b$failures
        if (grepl('precipitation', input$variable) && isTRUE(b$valid_intervals)) {
          d$Bootstrap.Zero.lower <- unname(b$zero_fraction[2])
          d$Bootstrap.Zero.upper <- unname(b$zero_fraction[3])
        }
        d$Bootstrap.status <- if (isTRUE(b$valid_intervals)) {
          'Current run'
        } else {
          'Intervals withheld: insufficient successful fits'
        }
      }
    }
    d
  })
  output$download_fit <- downloadHandler(
    filename = function() 'manila_mle_results.csv',
    content = function(file) {
      write.csv(results_table(), file, row.names = FALSE, na = '')
    },
    contentType = 'text/csv'
  )
}

server
