# Manila Climate Analytics | Base R data preparation
# From the directory containing the three NASA files, run Rscript clean_data.R
# to save a daily table and a quality summary. Shiny uses the same code in memory.

# Shared importer for Shiny and the standalone cleaning script. Base R only.
num <- function(x) suppressWarnings(as.numeric(gsub(',', '', trimws(as.character(x)), fixed=TRUE)))
read_climate <- function(path, filename) {
  lines <- readLines(path, warn=FALSE, encoding='UTF-8')
  lines <- sub('^\ufeff', '', lines)
  # Find a date/time header, allowing Giovanni metadata before the table.
  first <- tolower(trimws(gsub('"', '', sub(',.*$', '', lines), fixed=TRUE)))
  h <- which(grepl('^(date|time|datetime|timestamp|date/time|date_time|time[[:space:]]+.*)$', first) & grepl(',', lines, fixed=TRUE))
  if (!length(h)) stop(paste(filename, ': date/time header not found. Use Date as first CSV column.'))
  d <- read.csv(text=paste(lines[h[1]:length(lines)], collapse='\n'), check.names=FALSE,
                stringsAsFactors=FALSE, fill=TRUE, na.strings=c('', 'NA','NaN','null','-9999','-999','-1e30'))
  dates <- suppressWarnings(as.Date(substr(trimws(as.character(d[[1]])), 1, 10), format='%Y-%m-%d'))
  keep <- !is.na(dates)
  if (!any(keep)) stop(paste(filename, ': no ISO dates (YYYY-MM-DD) found.'))
  if (ncol(d)<2) stop(paste(filename, ': no climate columns found.'))
  out <- list()
  for (j in seq.int(2,ncol(d))) {
    nm <- trimws(names(d)[j]); v <- num(d[[j]])
    v[!is.finite(v) | abs(v)>1e20 | v %in% c(-9999,-999)] <- NA_real_
    if (!any(is.finite(v[keep]))) next
    if (grepl('^(value|data|mean|average|)$',nm,ignore.case=TRUE)) nm <- tools::file_path_sans_ext(filename)
    if (grepl('(^|[ _])(count|quality|flag|latitude|longitude|lat|lon|stdev|stddev|uncertainty)([ _]|$)',nm,ignore.case=TRUE)) next
    out[[length(out)+1L]] <- data.frame(Date=dates[keep], Variable=nm, Value=v[keep], stringsAsFactors=FALSE)
  }
  if (!length(out)) stop(paste(filename, ': no numeric climate data found.'))
  do.call(rbind,out)
}
combine_climate <- function(files) {
  all <- do.call(rbind,lapply(seq_len(nrow(files)), function(i) read_climate(files$datapath[i],files$name[i])))
  # Allow overlapping downloads only if observations agree; never silently average duplicates.
  all <- all[order(all$Variable,all$Date),]
  key <- paste(all$Variable,all$Date,sep='|')
  for (k in unique(key[duplicated(key)])) {
    v <- all$Value[key==k]; v <- v[is.finite(v)]
    if (length(v)>1 && max(v)-min(v)>1e-9*max(1,abs(v))) stop(paste('Conflicting duplicate variable/date:',k))
  }
  all <- all[order(is.na(all$Value)),]; key <- paste(all$Variable,all$Date,sep='|')
  all <- all[!duplicated(key),]
  all[order(all$Variable,all$Date),]
}
# Only these three files hold original measurements. Other tables, exported
# results and generated tables can safely sit alongside them.
climate_files <- function() {
  paths <- c("rainfall_rate.csv", "air_temperature.csv", "wind_speed.csv")
  absent <- paths[!file.exists(paths)]
  if (length(absent)) {
    stop("Missing climate file(s): ", paste(absent, collapse = ", "),
         ". Place these files beside ui.R and server.R, then restart the app.")
  }
  paths
}

load_manila_data <- function() {
  paths <- climate_files()
  d <- combine_climate(data.frame(datapath=paths, name=basename(paths), stringsAsFactors=FALSE))
  # The three bundled NASA GLDAS variables have known original units.
  rain <- grepl('Rainf_f_tavg', d$Variable, fixed=TRUE)
  temp <- grepl('Tair_f_tavg', d$Variable, fixed=TRUE)
  wind <- grepl('Wind_f_tavg', d$Variable, fixed=TRUE)
  if (!any(rain) || !any(temp) || !any(wind) || any(!(rain | temp | wind)))
    stop('Expected the three bundled GLDAS rainfall, temperature and wind variables.')
  d$Value[rain] <- d$Value[rain] * 86400
  d$Value[temp] <- d$Value[temp] - 273.15
  d$Variable[rain] <- 'Daily precipitation (mm/day)'
  d$Variable[temp] <- 'Air temperature (degrees C)'
  d$Variable[wind] <- 'Wind speed (m/s)'
  d[order(d$Variable,d$Date),]
}

# Validate all three series before filtering for a particular season or model.
clean_data <- function(write_files = FALSE) {
  daily <- load_manila_data()
  if (anyNA(daily$Date) || anyDuplicated(daily[c("Date", "Variable")])) {
    stop("Every output row must have a unique date and variable.")
  }
  expected <- seq(as.Date("1950-01-01"), as.Date("2009-12-31"), by = "day")
  by_variable <- split(daily, daily$Variable)
  audit <- do.call(rbind, lapply(by_variable, function(d) {
    v <- d$Value
    data.frame(
      Variable = d$Variable[1], Start = min(d$Date), End = max(d$Date),
      Rows = nrow(d), Missing_dates = sum(!expected %in% d$Date),
      Invalid_values = sum(!is.finite(v)), Zero_days = sum(v == 0, na.rm = TRUE),
      Minimum = min(v, na.rm = TRUE), Mean = mean(v, na.rm = TRUE),
      Maximum = max(v, na.rm = TRUE), stringsAsFactors = FALSE
    )
  }))
  if (nrow(audit) != 3L || any(audit$Rows != length(expected)) ||
      any(audit$Missing_dates != 0L) || any(audit$Invalid_values != 0L)) {
    stop("The bundled series should each contain 21,915 valid daily observations.")
  }
  nonnegative <- grepl("precipitation|Wind speed", daily$Variable)
  if (any(daily$Value[nonnegative] < 0)) stop("Negative rainfall or wind speed found.")


  if (write_files) {
    write.csv(daily, "manila_daily.csv", row.names = FALSE, na = "")
    write.csv(audit, "quality_report_local.csv", row.names = FALSE, na = "")
    print(audit, row.names = FALSE)
    message("Saved manila_daily.csv and quality_report_local.csv")
  }
  daily
}

if (sys.nframe() == 0L) invisible(clean_data(write_files = TRUE))
