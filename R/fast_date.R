#' Format a Date vector as strings without locale or timezone overhead.
#'
#' Converts days since 1970-01-01 to one of ten fixed layouts using pure
#' integer calendar arithmetic, so it is faster than [base::format()] on a
#' `Date` but does not honour the locale or accept arbitrary formats.
#' Fractional days are floored; `NA`, `NaN` and infinite values give `NA`.
#'
#' @param x A `Date` object, a `POSIXct`/`POSIXlt` date-time (converted with
#'   [base::as.Date()]), or a numeric vector of days since 1970-01-01.
#' @param format One of ten fixed layouts: the full dates `"iso"`
#'   (YYYY-MM-DD), `"compact"` (YYYYMMDD), `"dmy"` (DD/MM/YYYY),
#'   `"dmy_dash"` (DD-MM-YYYY) and `"ymd_slash"` (YYYY/MM/DD), or the
#'   partial `"y"` (YYYY), `"m"` (MM), `"d"` (DD), `"y-m"` (YYYY-MM) and
#'   `"m-d"` (MM-DD). The separator is part of the layout, so `"dmy"` and
#'   `"dmy_dash"` differ only in punctuation. Every field is zero-padded to
#'   a fixed width, so March is always `"03"`.
#' @param nthreads Positive integer per-call thread cap, or `NULL` to use the
#'   RcppParallel default. `1` forces serial execution.
#' @return Character vector the same length as `x`, with `names(x)` preserved.
#' @seealso [fas.Date()] for the reverse direction.
#' @family date and timestamp functions
#' @examples
#' d <- as.Date(c("2024-06-18", "1999-12-31", NA))
#' format_date(d)
#' format_date(d, "dmy")
#' format_date(d, "dmy_dash")
#' format_date(d, "compact")
#'
#' # Partial layouts are cheap blocking keys: year-month, month-day, year.
#' format_date(d, "y-m")
#' format_date(d, "m-d")
#' format_date(d, "y")
#' @export
format_date <-function(x, format = c("iso", "compact", "dmy", "dmy_dash",
                                     "ymd_slash", "y", "m", "d", "y-m",
                                     "m-d"),
                        nthreads = NULL) {
    format <- match.arg(format)
    x <- .as_day_count(x)
    .copy_names(fast_format_date_impl(as.double(x), .date_format_code(format),
                                      .as_nthreads(nthreads)), x)
}

#' Concatenate separate year/month/day fields into a formatted date string.
#'
#' Pure string-building (zero-padding plus punctuation): no calendar math
#' and no Date object involved, so it's faster than going through
#' [base::as.Date()] or [sprintf()] just to assemble a string. This is the
#' inverse of [date_parts()], which decomposes a Date into year/month/day
#' columns.
#'
#' @param year,month,day Numeric vectors, recycled to a common length.
#'   `NA`, non-integer-coercible, or out-of-width values (year outside
#'   0-9999, or month/day outside 0-99) produce `NA` for that element.
#'   There is no calendar validation — `month = 13` or `day = 99` are
#'   formatted as given, as long as they fit the field width. A partial
#'   `format` only reads, recycles and checks the fields it writes, so
#'   those are the only ones that have to be supplied.
#' @inheritParams format_date
#' @return Character vector recycled to the common length of the fields
#'   `format` writes.
#' @seealso [date_parts()] for the reverse direction.
#' @family date and timestamp functions
#' @examples
#' format_date_parts(c(2024, 1999), c(6, 12), c(18, 31))
#' format_date_parts(2024, 6, 18, format = "dmy")
#'
#' # A partial layout needs only its own fields.
#' format_date_parts(month = c(6, 12), day = c(18, 31), format = "m-d")
#' @export
format_date_parts <-function(year = 1970L, month = 1L, day = 1L,
                              format = c("iso", "compact", "dmy", "dmy_dash",
                                         "ymd_slash", "y", "m", "d", "y-m",
                                         "m-d"),
                              nthreads = NULL) {
    format <- match.arg(format)
    fields <- .date_format_fields[[format]]
    absent <- c(year = missing(year), month = missing(month),
                day = missing(day))[fields]
    if (any(absent))
        stop("`format = \"", format, "\"` needs `",
             paste(fields[absent], collapse = "`, `"), "`.")
    if (!is.numeric(year) || !is.numeric(month) || !is.numeric(day))
        stop("`year`, `month`, and `day` must be numeric vectors.")
    n <- max(c(year = length(year), month = length(month),
               day = length(day))[fields])
    year  <- rep_len(year,  n)
    month <- rep_len(month, n)
    day   <- rep_len(day,   n)
    fast_format_date_parts_impl(as.integer(year), as.integer(month),
                                as.integer(day), .date_format_code(format),
                                .as_nthreads(nthreads))
}

#' Decompose a Date vector into year, month, day integer columns.
#'
#' Splits every date in a single pass, which makes it a cheap way to build
#' blocking keys (for example "same birth year and month") in record linkage.
#' Missing dates give `NA` in all three columns.
#'
#' @inheritParams format_date
#' @return A data.frame with integer columns `year`, `month`, `day`.
#' @seealso [format_date_parts()] for the reverse direction.
#' @family date and timestamp functions
#' @examples
#' date_parts(as.Date(c("2024-06-18", "1999-12-31", NA)))
#' @export
date_parts <-function(x, nthreads = NULL) {
    x <- .as_day_count(x)
    fast_date_parts_impl(as.double(x), .as_nthreads(nthreads))
}

# The format code every date kernel takes, and the year/month/day fields each
# layout actually writes (the C++ side fills in the rest from 1970-01-01).
.date_format_code <- function(format) {
    switch(format, iso = 0L, compact = 1L, dmy = 2L, ymd_slash = 3L,
           y = 4L, m = 5L, d = 6L, "y-m" = 7L, "m-d" = 8L, dmy_dash = 9L)
}

.date_format_fields <- list(
    iso       = c("year", "month", "day"),
    compact   = c("year", "month", "day"),
    dmy       = c("year", "month", "day"),
    dmy_dash  = c("year", "month", "day"),
    ymd_slash = c("year", "month", "day"),
    y         = "year",
    m         = "month",
    d         = "day",
    "y-m"     = c("year", "month"),
    "m-d"     = c("month", "day")
)

# Days since 1970-01-01 from a Date, a date-time (via base::as.Date(), so its
# time-zone rules apply) or a plain number.
.as_day_count <- function(x) {
    if (inherits(x, c("POSIXct", "POSIXlt"))) x <- base::as.Date(x)
    if (inherits(x, "Date")) x <- unclass(x)
    if (!is.numeric(x))
        stop("`x` must be a Date or numeric vector of days since 1970-01-01, or a date-time.")
    x
}

#' Fast fixed-format date parsing and epoch day-count conversion
#'
#' For a character vector, parses dates much faster than [base::as.Date()]
#' by skipping locale handling, [strptime()], and multi-format
#' auto-detection entirely. In exchange, `x` must be in exactly one fixed
#' `format` (the same nine [format_date()] produces, so the two are natural
#' round-trip partners). Every value is checked: the length, the digit and
#' separator positions, and the calendar (month lengths and leap years), so
#' an impossible date such as `"2023-02-29"` becomes `NA`.
#'
#' @section Partial formats:
#' The `"y"`, `"m"`, `"d"`, `"y-m"` and `"m-d"` layouts carry only part of a
#' date, so the fields they leave out are filled from 1970-01-01: `"2008"`
#' parses as 2008-01-01, `"03"` as 1970-03-01 under `"m"` and as 1970-01-03
#' under `"d"`, `"2008-03"` as 2008-03-01, and `"03-01"` as 1970-03-01.
#' Fields are still fixed-width and zero-padded, so `"3"` is `NA` under
#' `"m"`, and the calendar check still applies against the filled-in year:
#' 1970 is not a leap year, so `"02-29"` is `NA` under `"m-d"`. A leap day
#' therefore needs a format that carries its own year.
#'
#' For a numeric vector, converts counts from a standard epoch (spreadsheet
#' serials, SAS/Stata/SPSS dates, MATLAB datenums, Julian days, ...) to
#' dates in one pass, with no origin string to parse. It replaces
#' `as.Date(x, origin = ...)`, and the `"excel"` epoch also handles Excel's
#' phantom 1900-02-29, which `as.Date(x, origin = "1899-12-30")` gets wrong
#' for serials below 61.
#'
#' @section Epochs:
#' | `origin` | Counts | Day 0 (or 1) |
#' |---|---|---|
#' | `"unix"` | days | 0 = 1970-01-01 (R's own `Date`) |
#' | `"excel"` | days | 1 = 1900-01-01, Excel 1900 date system (Windows, Lotus 1-2-3) |
#' | `"excel1904"` | days | 0 = 1904-01-01, Excel 1904 date system (old Mac Excel) |
#' | `"sas"`, `"stata"` | days | 0 = 1960-01-01 (SAS date values, Stata daily dates) |
#' | `"spss"` | seconds | 0 = 1582-10-14 |
#' | `"matlab"` | days | 1 = 0000-01-01 (`datenum`) |
#' | `"julian_day"` | days | 2440588 = 1970-01-01; days begin at noon |
#' | `"mjd"` | days | 0 = 1858-11-17 (Modified Julian Date) |
#' | `"rata_die"` | days | 1 = 0001-01-01 |
#'
#' Excel's 1900 system counts a 29 February 1900 that never existed, so
#' serial 60 gives `NA` and serials below it land one day later than a plain
#' 1899-12-30 origin would put them (as readxl and janitor do). Google
#' Sheets, LibreOffice and OLE automation dates have no such day: use
#' `origin = "1899-12-30"` for those.
#'
#' Fractional counts are floored to the day containing them, so an Excel
#' serial carrying a time of day gives that day, and a Julian date gives the
#' UTC calendar date. Unlike [base::as.Date()], which keeps the fraction
#' (and `NaN`/`Inf`), the result always holds whole days. Integer `x` on a
#' zero-offset epoch such as `"unix"` keeps integer storage, as
#' `base::as.Date(x)` does; every other epoch returns double days.
#'
#' @param x Character vector of dates, or numeric vector of counts from
#'   `origin`. Character `NA` elements, and elements that don't match
#'   `format` exactly (wrong length/separators/non-digits) or are not a
#'   real calendar date, become `NA`. Numeric `NA`, `NaN` and infinite
#'   values become `NA`. A `Date` is returned as is, and a `POSIXct` or
#'   `POSIXlt` date-time is converted with [base::as.Date()]; neither
#'   `format` nor `origin` may be given for those, since there is nothing
#'   left to parse.
#' @param format For character `x`: one of the full dates `"iso"`
#'   (YYYY-MM-DD), `"compact"` (YYYYMMDD), `"dmy"` (DD/MM/YYYY),
#'   `"dmy_dash"` (DD-MM-YYYY) and `"ymd_slash"` (YYYY/MM/DD), or one of
#'   the partial `"y"` (YYYY), `"m"` (MM), `"d"` (DD), `"y-m"` (YYYY-MM)
#'   and `"m-d"` (MM-DD) described under **Partial formats**. The
#'   separators are part of the format, not just the field order:
#'   `"18/06/2024"` needs `"dmy"` and `"18-06-2024"` needs `"dmy_dash"`,
#'   and each is `NA` under the other. Giving `format` for non-character
#'   `x` is an error rather than being ignored, so a format that does not
#'   match the data shows up as an error on the wrong input type instead of
#'   a column of `NA`.
#' @param origin For numeric `x`: a named epoch from the table under
#'   **Epochs** (case-insensitive), or any other day 0 as a `Date` or a
#'   `"YYYY-MM-DD"` string. Giving `origin` for non-numeric `x` is an
#'   error.
#' @param nthreads Positive integer per-call thread cap, or `NULL` to use the
#'   RcppParallel default. `1` forces serial execution.
#' @return A `Date` vector with the same length and names as `x`.
#' @seealso [format_date()] for the reverse direction.
#' @family date and timestamp functions
#' @examples
#' fas.Date(c("2024-06-18", "not a date", "2023-02-29", NA))   # bad input is NA
#' fas.Date("18/06/2024", format = "dmy")
#'
#' # The separators belong to the format, so a format has to match the data.
#' fas.Date("18-06-2024", format = "dmy")       # NA: "dmy" wants slashes
#' fas.Date("18-06-2024", format = "dmy_dash")  # this is the dashed one
#' fas.Date("2024-06-18")                       # the default "iso" reads this
#'
#' # Partial formats fill the missing fields from 1970-01-01
#' fas.Date("2008", format = "y")        # 2008-01-01
#' fas.Date("2008-03", format = "y-m")   # 2008-03-01
#' fas.Date("03-01", format = "m-d")     # 1970-03-01
#' fas.Date(c("03", "13"), format = "m") # 1970-03-01, then NA
#'
#' # Day counts from standard epochs
#' fas.Date(c(1, 59, 60, 61, 45000.75), origin = "excel")
#' fas.Date(23000L, origin = "sas")
#' fas.Date(2460000.5, origin = "julian_day")
#' fas.Date(100, origin = "2000-01-01")
#' @export
fas.Date <-function(x, format = c("iso", "compact", "dmy", "dmy_dash",
                                  "ymd_slash", "y", "m", "d", "y-m",
                                  "m-d"),
                    origin = "unix", nthreads = NULL) {
    if (inherits(x, c("Date", "POSIXct", "POSIXlt"))) {
        # Neither argument has anything to do on this path, so accepting one
        # silently would hide the mistake it is a sign of -- usually a
        # `format` that does not describe the strings the caller thought they
        # were passing. The character and numeric paths below already reject
        # the argument that cannot apply to them.
        if (!missing(format))
            stop("`format` applies to character `x`; a Date or date-time is already parsed.")
        if (!missing(origin))
            stop("`origin` applies to numeric `x`; a Date or date-time is already parsed.")
        if (inherits(x, "Date")) return(x)
        return(base::as.Date(x))
    }
    threads <- .as_nthreads(nthreads)
    if (is.numeric(x)) {
        if (!missing(format))
            stop("`format` applies to character `x`; numeric `x` is read from an `origin`.")
        if (inherits(x, "integer64")) x <- as.double(x)
        spec <- if (is.character(origin) && length(origin) == 1L)
            .date_epochs[[origin]]
        if (is.null(spec)) spec <- .epoch_spec(origin)
        return(fast_epoch_date_impl(x, spec, threads))
    }
    if (!is.character(x)) {
        if (all(is.na(x))) x <- as.character(x)
        else stop("`x` must be a character vector, or a numeric vector of counts from an `origin`.")
    } else if (!missing(origin)) {
        stop("`origin` applies to numeric `x`; character `x` is read with `format`.")
    }
    format <- match.arg(format)
    result <- .copy_names(
        fast_parse_date_impl(x, .date_format_code(format), threads), x
    )
    class(result) <- "Date"
    result
}

# A count x from each epoch is floor(x / divisor + frac) + shift days since
# 1970-01-01; `excel` = 1 also skips Excel's phantom 1900-02-29 (serial 60).
# Shifts are the 1970-based day number of each epoch's day 0, e.g.
# as.numeric(as.Date("1960-01-01")) = -3653.
.date_epochs <- list(
    unix       = c(divisor = 1,     frac = 0,   shift = 0,        excel = 0),
    excel      = c(divisor = 1,     frac = 0,   shift = -25569,   excel = 1),
    excel1904  = c(divisor = 1,     frac = 0,   shift = -24107,   excel = 0),
    sas        = c(divisor = 1,     frac = 0,   shift = -3653,    excel = 0),
    stata      = c(divisor = 1,     frac = 0,   shift = -3653,    excel = 0),
    spss       = c(divisor = 86400, frac = 0,   shift = -141428,  excel = 0),
    matlab     = c(divisor = 1,     frac = 0,   shift = -719529,  excel = 0),
    julian_day = c(divisor = 1,     frac = 0.5, shift = -2440588, excel = 0),
    mjd        = c(divisor = 1,     frac = 0,   shift = -40587,   excel = 0),
    rata_die   = c(divisor = 1,     frac = 0,   shift = -719163,  excel = 0)
)

# Slow path of the origin lookup in fas.Date(): other spellings of a named
# epoch, and custom day 0s given as a Date or "YYYY-MM-DD" string.
.epoch_spec <- function(origin) {
    days <- NA_real_
    if (inherits(origin, "Date")) {
        if (length(origin) == 1L) days <- floor(unclass(origin))
    } else if (is.character(origin) && length(origin) == 1L && !is.na(origin)) {
        spec <- .date_epochs[[tolower(origin)]]
        if (!is.null(spec)) return(spec)
        days <- fast_parse_date_impl(origin, 0L, 1L)
    }
    if (!is.finite(days))
        stop("`origin` must be one of ",
             paste0("\"", names(.date_epochs), "\"", collapse = ", "),
             ", a Date, or a \"YYYY-MM-DD\" string.")
    c(divisor = 1, frac = 0, shift = days, excel = 0)
}

#' Fast fixed-format timestamp parsing
#'
#' Parses strict, locale-free timestamps directly into UTC seconds since the
#' Unix epoch. Unlike [base::as.POSIXct()], this function does not consult a
#' timezone database or try multiple formats. Calendar dates are validated,
#' including month lengths and leap years.
#'
#' @param x Character vector. Malformed or out-of-range values become `NA`.
#' @param format One of `"iso"` (`YYYY-MM-DD HH:MM:SS`), `"rfc3339"`
#'   (`YYYY-MM-DDTHH:MM:SSZ`), `"compact"` (`YYYYMMDDHHMMSS`), or
#'   `"iso_offset"` (`YYYY-MM-DDTHH:MM:SS+HH:MM`). Except in `"compact"`,
#'   the seconds may carry a fraction (`09:15:00.250`). `"rfc3339"` and
#'   `"iso_offset"` both accept `Z` or a numeric offset, as RFC 3339 does,
#'   and also a lower-case `t`/`z` or a space before the time.
#' @param nthreads Positive integer per-call thread cap, or `NULL` to use the
#'   RcppParallel default. `1` forces serial execution.
#' @return A `POSIXct` vector in UTC with the same length and names as `x`.
#' @seealso [format_datetime()], [fas.Date()]
#' @family date and timestamp functions
#' @examples
#' # 2023 is not a leap year, so the second value is NA.
#' fas.POSIXct(c("2024-06-18 09:15:00", "2023-02-29 00:00:00"))
#' fas.POSIXct("20240618091500", format = "compact")
#' fas.POSIXct(c("2024-06-18T09:15:00.25Z", "2024-06-18T19:15:00+10:00"),
#'             format = "rfc3339")
#' @export
fas.POSIXct <-function(
    x,
    format = c("iso", "rfc3339", "compact", "iso_offset"),
    nthreads = NULL
) {
    if (!is.character(x)) {
        if (all(is.na(x))) x <- as.character(x)
        else stop("`x` must be a character vector.")
    }
    format <- match.arg(format)
    code <- switch(
        format, iso = 0L, rfc3339 = 1L, compact = 2L, iso_offset = 3L
    )
    result <- .copy_names(
        fast_parse_datetime_impl(x, code, .as_nthreads(nthreads)), x
    )
    structure(result, class = c("POSIXct", "POSIXt"), tzone = "UTC")
}

#' Fast fixed-format timestamp formatting
#'
#' Formats Unix-epoch seconds without locale or timezone-database overhead.
#' The `"iso_offset"` form applies one fixed numeric offset to every value;
#' other formats are emitted in UTC.
#'
#' @param x A `POSIXct` object or numeric vector of seconds since
#'   1970-01-01 00:00:00 UTC.
#' @param format One of the four formats accepted by [fas.POSIXct()].
#' @param offset Fixed offset written by `format = "iso_offset"`, as `"Z"`
#'   or a signed `"+HH:MM"`/`"-HH:MM"` string. It must be `"Z"` for other
#'   formats.
#' @param nthreads Positive integer per-call thread cap, or `NULL` to use the
#'   RcppParallel default. `1` forces serial execution.
#' @return Character vector the same length as `x`.
#' @seealso [fas.POSIXct()], [format_date()]
#' @family date and timestamp functions
#' @examples
#' ts <- fas.POSIXct("2024-06-18 09:15:00")
#' format_datetime(ts, "rfc3339")
#' # The same instant, written with a +10:00 offset (wall-clock 19:15).
#' format_datetime(ts, "iso_offset", offset = "+10:00")
#' @export
format_datetime <-function(
    x,
    format = c("iso", "rfc3339", "compact", "iso_offset"),
    offset = "Z",
    nthreads = NULL
) {
    if (inherits(x, "POSIXct")) x <- unclass(x)
    if (!is.numeric(x))
        stop("`x` must be POSIXct or numeric Unix-epoch seconds.")
    format <- match.arg(format)
    offset_minutes <- .datetime_offset_minutes(offset)
    if (!identical(format, "iso_offset") && offset_minutes != 0L)
        stop("`offset` must be \"Z\" unless `format = \"iso_offset\"`.")
    code <- switch(
        format, iso = 0L, rfc3339 = 1L, compact = 2L, iso_offset = 3L
    )
    .copy_names(fast_format_datetime_impl(
        as.double(x), code, offset_minutes, .as_nthreads(nthreads)
    ), x)
}

.datetime_offset_minutes <- function(offset) {
    if (!is.character(offset) || length(offset) != 1L || is.na(offset))
        stop("`offset` must be one non-missing string.")
    if (identical(offset, "Z")) return(0L)
    if (!base::grepl("^[+-][0-9]{2}:[0-9]{2}$", offset))
        stop("`offset` must be \"Z\" or a signed \"+HH:MM\"/\"-HH:MM\" string.")
    hours <- as.integer(substr(offset, 2L, 3L))
    minutes <- as.integer(substr(offset, 5L, 6L))
    if (hours > 23L || minutes > 59L)
        stop("`offset` hour must be <= 23 and minute must be <= 59.")
    value <- hours * 60L + minutes
    if (substr(offset, 1L, 1L) == "-") -value else value
}
