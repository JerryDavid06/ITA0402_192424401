# Smart Agriculture framework: Tasks 7 and 8
# All data are simulated. Base R only. Run from top to bottom.

############################################################
# TASK 7: Object-oriented farm and crop model
############################################################

# ---- 7.4 S3 Constructor and Validator ----
print_table <- function(x) {
  x[] <- lapply(x, as.character)
  cat(paste(names(x), collapse="|"), "\n", sep="")
  for (i in seq_len(nrow(x)))
    cat(paste(unlist(x[i, ]), collapse="|"), "\n", sep="")
}
new_crop <- function(id, area, moisture, type) {
  obj <- list(id=id, area=area, moisture=moisture)
  class(obj) <- c(type, "crop")
  validate_crop(obj)
}
validate_crop <- function(x) {
  if (x$area <= 0) stop("area must be positive")
  if (x$moisture < 0 || x$moisture > 100)
    stop("moisture must be between 0 and 100")
  x
}
f1 <- new_crop("FD01", 1.2, 31.5, "rice")
f4 <- new_crop("FD04", 1.5, 18.2, "cotton")
f5 <- new_crop("FD05", 0.9, 17.4, "groundnut")
class(f1)
unclass(f1)

# ---- 7.5 Generic Functions and Methods ----
water_need <- function(x, ...) UseMethod("water_need")
water_need.crop   <- function(x, ...) 16
water_need.rice   <- function(x, ...) 32
water_need.cotton <- function(x, ...) 20
print.crop <- function(x, ...) {
  cat("Field", x$id, "-", class(x)[1], "\n")
  cat("Area:", x$area, "ha, moisture:", x$moisture, "%\n")
  cat("Required:", water_need(x), "%\n")
  invisible(x)
}
f1
f5

# ---- 7.6 Polymorphism over Many Objects ----
crops <- list(f1, f4, f5)
status <- data.frame(
  field = sapply(crops, function(x) x$id),
  crop = sapply(crops, function(x) class(x)[1]),
  moisture = sapply(crops, function(x) x$moisture),
  required = sapply(crops, water_need))
status$action <- ifelse(status$moisture < status$required,
                        "Irrigate", "Adequate")
print_table(status)

# ---- 7.7 Extending a Method with NextMethod() ----
print.rice <- function(x, ...) {
  NextMethod()
  cat("Note: check standing water in the bund\n")
  invisible(x)
}
f1
result <- tryCatch(new_crop("FD09", -1, 20, "rice"),
  error=function(e) conditionMessage(e))
result

# ---- 7.8 S4 Classes with Formal Slots ----
library(methods)
setClass("Field", representation(id="character",
  area="numeric", crop="character"))
setValidity("Field", function(object) {
  if (length(object@area) != 1 || object@area <= 0)
    return("area must be one positive number")
  TRUE
})
a <- new("Field", id="FD01", area=1.2, crop="Rice")
a@crop
validObject(a)
msg <- tryCatch(new("Field", id="FD02", area=-2, crop="Rice"),
  error=function(e) conditionMessage(e))
msg
wrong <- tryCatch(new("Field", id="FD03", area="big",
  crop="Maize"), error=function(e) "wrong type rejected")
wrong

# ---- 7.9 S4 Generics and Inheritance ----
setClass("SensorField", contains="Field",
  representation(moisture="numeric"))
setGeneric("describe", function(obj) standardGeneric("describe"))
setMethod("describe", "Field", function(obj)
  cat(obj@id, obj@crop, obj@area, "ha\n"))
setMethod("describe", "SensorField", function(obj) {
  callNextMethod()
  cat("Latest moisture:", obj@moisture, "%\n")
})
s <- new("SensorField", a, moisture=31.5)
describe(a)
describe(s)
is(s, "Field")

# ---- 7.10 Reference Classes for Changing State ----
FarmAccount <- setRefClass("FarmAccount",
  fields=list(name="character", records="data.frame"),
  methods=list(
    add = function(id, crop, area, moisture) {
      if (id %in% records$id) stop("duplicate field id")
      records <<- rbind(records, data.frame(id=id,
        crop=crop, area=area, moisture=moisture))
    },
    update = function(id, value) {
      stopifnot(id %in% records$id, value >= 0, value <= 100)
      records$moisture[records$id == id] <<- value
    },
    total_area = function() sum(records$area)))
farm <- FarmAccount$new(name="Green Acre",
                        records=data.frame())
farm$add("FD01", "Rice", 1.2, 31.5)
farm$add("FD02", "Rice", 0.8, 36.0)
farm$update("FD01", 34.0)
print_table(farm$records)
farm$total_area()

# ---- 7.11 Reference Behaviour and Copying ----
same <- farm
separate <- farm$copy()
same$update("FD02", 25)
c(original = farm$records$moisture[2],
  separate_copy = separate$records$moisture[2])
dup <- tryCatch(farm$add("FD01", "Rice", 1, 30),
  error=function(e) conditionMessage(e))
dup

# ---- 7.12 Visualising the Objects ----
png("t7fig1.png", width=1500, height=900, res=200)
par(family="serif", mar=c(4,4,1,1))
bp <- barplot(status$moisture, names.arg=status$field,
  col="white", ylim=c(0,40), xlab="Field",
  ylab="Soil moisture (%)")
points(bp, status$required, pch=4, lwd=2)
legend("topright", "Required level", pch=4, bty="n")
invisible(dev.off())

############################################################
# TASK 8: Reusable R function library
############################################################

# ---- 8.4 Sample Data ----
print_table <- function(x) {
  x[] <- lapply(x, as.character)
  x[is.na(x)] <- "NA"
  cat(paste(names(x), collapse="|"), "\n", sep="")
  for (i in seq_len(nrow(x)))
    cat(paste(unlist(x[i, ]), collapse="|"), "\n", sep="")
}
fields <- data.frame(field_id=sprintf("FD%02d", 1:8),
  crop=c("Rice","Rice","Maize","Cotton",
         "Groundnut","Maize","Rice","Cotton"),
  area_ha=c(1.2,0.8,2.0,1.5,0.9,1.1,1.8,1.4),
  moisture=c(31.5,36,NA,18.2,17.4,140,30.8,21.5),
  min_moist=c(32,32,24,20,16,24,32,20))
print_table(fields)

# ---- 8.5 Validation Functions ----
check_fields <- function(df) {
  need <- c("field_id","crop","area_ha","moisture","min_moist")
  lost <- setdiff(need, names(df))
  if (length(lost))
    stop("missing columns: ", paste(lost, collapse=", "))
  if (anyDuplicated(df$field_id)) stop("duplicate field_id")
  if (any(df$area_ha <= 0, na.rm=TRUE)) stop("invalid area")
  TRUE
}
is_valid <- function(x, lower=0, upper=100)
  !is.na(x) & x >= lower & x <= upper
check_fields(fields)
is_valid(fields$moisture)

# ---- 8.6 Conversion and Cleaning ----
acre_to_ha <- function(acre) {
  stopifnot(is.numeric(acre))
  acre * 0.404686
}
clean_readings <- function(x, lower=0, upper=100) {
  bad <- !is.na(x) & !is_valid(x, lower, upper)
  if (any(bad)) warning(sum(bad), " impossible value(s) set to NA")
  x[bad] <- NA
  x
}
round(acre_to_ha(c(1, 2.5)), 3)
note <- NULL
fields$moisture <- withCallingHandlers(
  clean_readings(fields$moisture),
  warning=function(w) {
    note <<- conditionMessage(w)
    invokeRestart("muffleWarning")
  })
note
fields$moisture

# ---- 8.7 Status and Summary Functions ----
moisture_status <- function(value, threshold) {
  out <- ifelse(is.na(value), "No data",
          ifelse(value < threshold, "Irrigate", "Adequate"))
  factor(out, levels=c("Irrigate","Adequate","No data"))
}
field_summary <- function(df, var, by="crop") {
  parts <- split(df[[var]], df[[by]])
  data.frame(group=names(parts),
    n=sapply(parts, function(v) sum(!is.na(v))),
    mean=sapply(parts, function(v) round(mean(v, na.rm=TRUE), 2)),
    row.names=NULL)
}
table(moisture_status(fields$moisture, fields$min_moist))
print_table(field_summary(fields, "moisture"))
print_table(field_summary(fields, "area_ha"))

# ---- 8.8 Error Handling Wrapper ----
safe_run <- function(f, ...) {
  tryCatch(f(...), error=function(e) {
    message("Error: ", conditionMessage(e))
    NA
  })
}
safe_run(acre_to_ha, 3)
safe_run(acre_to_ha, "three")

# ---- 8.9 Closures and Function Factories ----
make_alert <- function(limit) {
  force(limit)
  function(x) !is.na(x) & x < limit
}
rice_alert <- make_alert(32)
cotton_alert <- make_alert(20)
rice_alert(c(31.5, 36, 30.8))
cotton_alert(c(18.2, 21.5))

# ---- 8.10 Higher-order Functions ----
short <- mapply(function(m, t) max(t - m, 0),
                fields$moisture, fields$min_moist)
names(short) <- fields$field_id
short
Filter(function(v) !is.na(v) && v > 0, short)
Reduce(`+`, fields$area_ha, accumulate=TRUE)

# ---- 8.11 The Report Function ----
farm_report <- function(df, ...) {
  check_fields(df)
  df$moisture <- clean_readings(df$moisture, ...)
  df$status <- moisture_status(df$moisture, df$min_moist)
  df$shortfall <- round(pmax(df$min_moist - df$moisture, 0), 1)
  df[order(df$status, -df$shortfall),
     c("field_id","crop","moisture","status","shortfall")]
}
print_table(farm_report(fields))

# ---- 8.12 Saving and Loading the Library ----
lib <- c("check_fields","is_valid","acre_to_ha",
  "clean_readings","moisture_status","field_summary",
  "safe_run","make_alert","farm_report")
dump(lib, file="agri_library.R")
agri <- new.env()
sys.source("agri_library.R", envir=agri)
length(ls(agri))
identical(agri$farm_report(fields), farm_report(fields))

# ---- 8.13 Testing the Library ----
stopifnot(
  isTRUE(all.equal(acre_to_ha(1), 0.404686)),
  identical(is_valid(c(5, -1, NA)), c(TRUE, FALSE, FALSE)),
  as.character(moisture_status(10, 20)) == "Irrigate",
  as.character(moisture_status(20, 20)) == "Adequate",
  make_alert(10)(5))
cat("All tests passed\n")
missing_col <- tryCatch(check_fields(fields[, -2]),
  error=function(e) conditionMessage(e))
missing_col

# ---- 8.14 Graphical Output ----
png("t8fig1.png", width=1500, height=900, res=200)
par(family="serif", mar=c(4,4,1,1))
barplot(short, col="white", ylab="Moisture shortfall (%)",
        xlab="Field")
invisible(dev.off())

# ---- 8.15 Using the Library with a New Batch ----
new_day <- fields
new_day$moisture <- c(33, 30.5, 25, 19, 15.5, 26, 34, 18)
result <- agri$farm_report(new_day)
print_table(result)
table(result$status)
print_table(agri$field_summary(new_day, "moisture"))
