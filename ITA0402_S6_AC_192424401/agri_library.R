check_fields <-
function (df) 
{
    need <- c("field_id", "crop", "area_ha", "moisture", "min_moist")
    lost <- setdiff(need, names(df))
    if (length(lost)) 
        stop("missing columns: ", paste(lost, collapse = ", "))
    if (anyDuplicated(df$field_id)) 
        stop("duplicate field_id")
    if (any(df$area_ha <= 0, na.rm = TRUE)) 
        stop("invalid area")
    TRUE
}
is_valid <-
function (x, lower = 0, upper = 100) 
!is.na(x) & x >= lower & x <= upper
acre_to_ha <-
function (acre) 
{
    stopifnot(is.numeric(acre))
    acre * 0.40468599999999999
}
clean_readings <-
function (x, lower = 0, upper = 100) 
{
    bad <- !is.na(x) & !is_valid(x, lower, upper)
    if (any(bad)) 
        warning(sum(bad), " impossible value(s) set to NA")
    x[bad] <- NA
    x
}
moisture_status <-
function (value, threshold) 
{
    out <- ifelse(is.na(value), "No data", ifelse(value < threshold, 
        "Irrigate", "Adequate"))
    factor(out, levels = c("Irrigate", "Adequate", "No data"))
}
field_summary <-
function (df, var, by = "crop") 
{
    parts <- split(df[[var]], df[[by]])
    data.frame(group = names(parts), n = sapply(parts, function(v) sum(!is.na(v))), 
        mean = sapply(parts, function(v) round(mean(v, na.rm = TRUE), 
            2)), row.names = NULL)
}
safe_run <-
function (f, ...) 
{
    tryCatch(f(...), error = function(e) {
        message("Error: ", conditionMessage(e))
        NA
    })
}
make_alert <-
function (limit) 
{
    force(limit)
    function(x) !is.na(x) & x < limit
}
farm_report <-
function (df, ...) 
{
    check_fields(df)
    df$moisture <- clean_readings(df$moisture, ...)
    df$status <- moisture_status(df$moisture, df$min_moist)
    df$shortfall <- round(pmax(df$min_moist - df$moisture, 0), 
        1)
    df[order(df$status, -df$shortfall), c("field_id", "crop", 
        "moisture", "status", "shortfall")]
}
