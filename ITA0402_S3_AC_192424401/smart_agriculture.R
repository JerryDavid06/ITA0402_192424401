# Integrated R Data Representation Framework for Smart Agriculture and Crop Monitoring
# All data are simulated for academic demonstration. Base R only.

############################################################
# TASK 1: Platform enquiry and data architecture blueprint
############################################################

# ---- 1.8 Data Architecture Blueprint ----
png("fig1.png", width=1400, height=1500, res=200)
par(mar=c(0,0,0,0), family="serif")
plot.new(); plot.window(xlim=c(0,10), ylim=c(0,10))
layers <- c("1. Source layer: registers, sensors, field notes",
  "2. Representation layer: vectors, factors, lists",
  "3. Validation layer: type, range and key checks",
  "4. Integration layer: merged data frames",
  "5. Output layer: tables, alerts and charts")
y <- c(9, 7, 5, 3, 1)
rect(0.5, y-0.6, 9.5, y+0.6, lwd=2)
text(5, y, layers, cex=1)
arrows(5, y[-5]-0.65, 5, y[-1]+0.65, length=0.1, lwd=2)
invisible(dev.off())

# ---- 1.11 Implementing the Blueprint Skeleton ----
print_table <- function(x) {
  x[] <- lapply(x, as.character)
  x[is.na(x)] <- "NA"
  cat(paste(names(x), collapse="|"), "\n", sep="")
  for (i in seq_len(nrow(x)))
    cat(paste(unlist(x[i, ]), collapse="|"), "\n", sep="")
}
blueprint <- list(
  platform = "Smart Agriculture and Crop Monitoring",
  layers = c("Source", "Representation", "Validation",
             "Integration", "Output"),
  entities = c("Farm", "Field", "Sensor", "Reading"),
  keys = c(Farm="farm_id", Field="field_id",
           Sensor="sensor_id", Reading="field_id + date")
)
str(blueprint, vec.len=2)

# ---- 1.12 Validation Rules as Code ----
rules <- data.frame(
  variable = c("moisture", "temp_c", "humidity", "ph"),
  lower = c(0, 0, 0, 3),
  upper = c(100, 55, 100, 10))
in_range <- function(value, name) {
  r <- rules[rules$variable == name, ]
  !is.na(value) & value >= r$lower & value <= r$upper
}
test <- c(28.5, 140, NA, 0)
print_table(data.frame(moisture = test,
                       valid = in_range(test, "moisture")))

############################################################
# TASK 2: Farm and field core-data representation
############################################################

# ---- 2.2 Vectors for Core Attributes ----
field_id <- sprintf("FD%02d", 1:8)
farm_ref <- rep(c("FM01","FM02","FM03","FM04"), each=2)
area_ha  <- c(1.2, 0.8, 2.0, 1.5, 0.9, 1.1, 1.8, 1.4)
irrigated <- c(TRUE,TRUE,FALSE,TRUE,TRUE,FALSE,TRUE,TRUE)
sapply(list(field_id=field_id, area_ha=area_ha,
            irrigated=irrigated), class)
sum(area_ha)
area_ha[irrigated]

# ---- 2.3 Factors for Categorical Data ----
crop <- factor(c("Rice","Rice","Maize","Cotton",
                 "Groundnut","Maize","Rice","Cotton"),
  levels=c("Rice","Maize","Cotton","Groundnut"))
soil <- factor(c("Clay","Clay","Loam","Loam",
                 "Sandy","Loam","Clay","Sandy"))
stage <- factor(c("Vegetative","Flowering","Vegetative",
  "Flowering","Sowing","Maturity","Vegetative","Flowering"),
  levels=c("Sowing","Vegetative","Flowering","Maturity"),
  ordered=TRUE)
table(crop)
stage >= "Flowering"
factor("Paddy", levels=levels(crop))

# ---- 2.4 The Farm and Field Tables ----
farms <- data.frame(
  farm_id = c("FM01","FM02","FM03","FM04"),
  farm_name = c("Green Acre","River Side",
                "Sun Field","Hill View"),
  manager = c("Arun","Meena","Karthik","Divya"))
fields <- data.frame(field_id, farm_id=farm_ref, area_ha,
  crop, soil, stage, irrigated)
print_table(farms)
print_table(fields)

# ---- 2.5 Validating the Core Data ----
validate_core <- function(farms, fields) {
  c(unique_farm  = !any(duplicated(farms$farm_id)),
    unique_field = !any(duplicated(fields$field_id)),
    positive_area = all(fields$area_ha > 0, na.rm=FALSE),
    farm_exists  = all(fields$farm_id %in% farms$farm_id),
    crop_present = !any(is.na(fields$crop)))
}
validate_core(farms, fields)
bad <- fields
bad$area_ha[2] <- -1
bad$farm_id[3] <- "FM09"
validate_core(farms, bad)

# ---- 2.6 Safe Entry of a New Field ----
add_field <- function(tbl, new) {
  if (new$field_id %in% tbl$field_id)
    stop("field_id already exists")
  if (new$area_ha <= 0) stop("area must be positive")
  rbind(tbl, new)
}
new <- fields[1, ]
result <- tryCatch(add_field(fields, new),
  error = function(e) conditionMessage(e))
result
new$field_id <- "FD09"
nrow(add_field(fields, new))
nrow(fields)

# ---- 2.7 Daily Readings as a Matrix ----
set.seed(123)
dates <- as.Date("2026-12-14") + 0:6
base <- c(38, 41, 27, 22, 17, 29, 36, 24)
moist <- t(sapply(base, function(b)
  round(b - 0.8*(0:6) + rnorm(7, 0, 1), 1)))
dimnames(moist) <- list(field_id, format(dates, "%d-%b"))
moist["FD03", 4] <- NA
moist["FD06", 2] <- 140
print_table(data.frame(Field=field_id, moist,
                       check.names=FALSE))

clean <- moist
flag <- !in_range(moist, "moisture")
clean[flag] <- NA
pos <- which(matrix(flag, 8, 7), arr.ind=TRUE)
print_table(data.frame(field=field_id[pos[,1]],
  date=format(dates[pos[,2]]), raw=moist[pos]))
field_mean <- round(rowMeans(clean, na.rm=TRUE), 2)
field_mean

# ---- 2.8 Three-dimensional Array ----
temp <- matrix(round(rnorm(56, 30, 1.5), 1), 8, 7)
hum  <- matrix(round(rnorm(56, 68, 5), 1), 8, 7)
readings <- array(c(clean, temp, hum), dim=c(8,7,3),
  dimnames=list(field_id, format(dates),
                c("moisture","temp_c","humidity")))
dim(readings)
readings["FD05", "2026-12-20", ]
round(apply(readings, 3, mean, na.rm=TRUE), 2)

# ---- 2.9 List Representation of One Field ----
field_record <- function(id) {
  list(info = fields[fields$field_id == id, 1:4],
       moisture = clean[id, ],
       latest = unname(clean[id, 7]))
}
str(field_record("FD05"), vec.len=3)

# ---- 2.10 An S3 Class for Farm Data ----
agri_core <- function(farms, fields) {
  stopifnot(all(validate_core(farms, fields)))
  structure(list(farms=farms, fields=fields),
            class="agri_core")
}
print.agri_core <- function(x, ...) {
  cat("Farms:", nrow(x$farms), "\n")
  cat("Fields:", nrow(x$fields), "\n")
  cat("Area (ha):", sum(x$fields$area_ha), "\n")
}
core <- agri_core(farms, fields)
core
class(core)

# ---- 2.11 Integrating Farm, Field and Reading Data ----
limits <- data.frame(
  crop = c("Rice","Maize","Cotton","Groundnut"),
  min_moist = c(32, 24, 20, 16))
latest <- data.frame(field_id, moisture=unname(clean[,7]))
master <- merge(fields, farms, by="farm_id")
master <- merge(master, latest, by="field_id")
master <- merge(master, limits, by="crop")
master <- master[order(master$field_id), ]
master$alert <- ifelse(master$moisture < master$min_moist,
                       "Irrigate", "Adequate")
print_table(master[, c("field_id","farm_name","crop",
  "moisture","min_moist","alert")])

# ---- 2.12 Summaries by Crop and Farm ----
by_crop <- aggregate(area_ha ~ crop, data=fields, FUN=sum)
print_table(by_crop)
by_farm <- aggregate(cbind(area_ha, moisture) ~ farm_name,
  data=master, FUN=mean)
by_farm[, 2:3] <- round(by_farm[, 2:3], 2)
names(by_farm) <- c("farm","mean_area_ha","mean_moisture")
print_table(by_farm)

# ---- 2.13 Graphical Representation ----
png("fig2.png", width=1500, height=900, res=200)
par(family="serif", mar=c(4,4,1,1))
bp <- barplot(master$moisture, names.arg=master$field_id,
  col="white", border="black", ylim=c(0,45),
  ylab="Soil moisture (%)", xlab="Field")
points(bp, master$min_moist, pch=4, lwd=2)
legend("topright", "Crop threshold", pch=4, bty="n")
invisible(dev.off())
