# Smart Agriculture framework: Tasks 5 and 6
# All data are simulated. Base R only. Run from top to bottom.

############################################################
# TASK 5: Multi-dimensional farm observation array model
############################################################

# ---- 5.4 Setting up the Dimensions ----
print_table <- function(x) {
  x[] <- lapply(x, as.character)
  x[is.na(x)] <- "NA"
  cat(paste(names(x), collapse="|"), "\n", sep="")
  for (i in seq_len(nrow(x)))
    cat(paste(unlist(x[i, ]), collapse="|"), "\n", sep="")
}
field_id <- sprintf("FD%02d", 1:8)
dates <- as.character(as.Date("2026-12-14") + 0:6)
variables <- c("moisture", "temp_c", "humidity")
sessions <- c("Morning", "Evening")
dn <- list(field=field_id, date=dates,
           variable=variables, session=sessions)
sapply(dn, length)
prod(sapply(dn, length))

# ---- 5.5 Filling the Array ----
set.seed(2026)
obs <- array(NA_real_, dim=sapply(dn, length), dimnames=dn)
base <- c(38, 41, 27, 22, 17, 29, 36, 24)
for (s in 1:2) {
  for (f in 1:8) {
    obs[f, , "moisture", s] <- round(base[f] - 0.8*(0:6)
      - 1.5*(s - 1) + rnorm(7, 0, 0.6), 1)
    obs[f, , "temp_c", s] <- round(rnorm(7, 25 + 5*(s-1), 1), 1)
    obs[f, , "humidity", s] <- round(rnorm(7, 75 - 9*(s-1), 3), 1)
  }
}
dim(obs)
obs["FD01", 1:4, , "Morning"]

# ---- 5.6 Introducing and Detecting Faults ----
obs["FD02", 3, "moisture", "Morning"] <- NA
obs["FD05", 5, "temp_c", "Evening"] <- 88
obs["FD07", 2, "humidity", "Morning"] <- 130
low  <- c(moisture=0, temp_c=0, humidity=0)
high <- c(moisture=100, temp_c=55, humidity=100)
clean <- obs
for (v in variables) {
  x <- clean[, , v, ]
  x[!is.na(x) & (x < low[v] | x > high[v])] <- NA
  clean[, , v, ] <- x
}
pos <- which(is.na(clean), arr.ind=TRUE)
faults <- data.frame(field=field_id[pos[,1]],
  date=dates[pos[,2]], variable=variables[pos[,3]],
  session=sessions[pos[,4]], raw=obs[pos])
print_table(faults)

# ---- 5.7 Completeness of the Data ----
done <- apply(!is.na(clean), 3, mean) * 100
round(done, 2)

# ---- 5.8 Slicing the Array ----
clean["FD03", "2026-12-20", , ]
clean[, "2026-12-14", "moisture", ]

# ---- 5.9 Summaries with apply() ----
field_mean <- apply(clean, c(1, 3), mean, na.rm=TRUE)
print_table(data.frame(field=field_id,
                       round(field_mean, 2)))
session_mean <- apply(clean, c(3, 4), mean, na.rm=TRUE)
round(session_mean, 2)

# ---- 5.10 Collapsing Sessions into Daily Values ----
daily <- apply(clean, c(1, 2, 3), mean, na.rm=TRUE)
dim(daily)
print_table(data.frame(field=field_id,
  round(daily[, 5:7, "moisture"], 2), check.names=FALSE))

# ---- 5.11 Rearranging Dimensions ----
by_var <- aperm(clean, c("variable","field","date","session"))
dim(by_var)
identical(by_var["moisture","FD04", 2, 1],
          clean["FD04", 2, "moisture", 1])

# ---- 5.12 Weekly Change and Alerts ----
threshold <- c(32, 32, 24, 20, 16, 24, 32, 20)
change <- daily[, 7, "moisture"] - daily[, 1, "moisture"]
latest <- daily[, 7, "moisture"]
report <- data.frame(field=field_id,
  latest=round(latest, 2), threshold=threshold,
  change=round(change, 2),
  alert=ifelse(latest < threshold, "Irrigate", "Adequate"))
print_table(report)

# ---- 5.13 Graphical Presentation ----
png("t5fig1.png", width=1500, height=900, res=200)
par(family="serif", mar=c(4,4,1,1))
matplot(t(daily[, , "moisture"]), type="b", col="black",
  lty=1:8, pch=1:8, xaxt="n", xlim=c(1, 8.6),
  xlab="Date (December 2026)", ylab="Soil moisture (%)")
axis(1, at=1:7, labels=14:20)
legend("right", field_id, lty=1:8, pch=1:8, bty="n", cex=0.7)
invisible(dev.off())

png("t5fig2.png", width=1500, height=900, res=200)
par(family="serif", mar=c(4,4,1,1))
barplot(t(field_mean[, c("temp_c","humidity")]), beside=TRUE,
  col=c("black","white"), ylim=c(0,95), ylab="Weekly mean")
legend("top", c("Temperature (C)","Humidity (%)"),
  fill=c("black","white"), horiz=TRUE, bty="n")
invisible(dev.off())

# ---- 5.14 Verifying the Array Model ----
total <- 0; count <- 0
for (d in dates) {
  x <- clean["FD04", d, "moisture", "Morning"]
  if (!is.na(x)) { total <- total + x; count <- count + 1 }
}
all.equal(total / count,
          mean(clean["FD04", , "moisture", "Morning"], na.rm=TRUE))
round(apply(clean, 3, range, na.rm=TRUE), 1)

############################################################
# TASK 6: Integrated farm record, factor and data-frame layer
############################################################

# ---- 6.3 Farm Records as Lists ----
make_farm <- function(id, name, manager, fields)
  list(id=id, name=name, manager=manager, fields=fields)
farm_list <- list(
  make_farm("FM01","Green Acre","Arun", c("FD01","FD02")),
  make_farm("FM02","River Side","Meena", c("FD03","FD04")),
  make_farm("FM03","Sun Field","Karthik", c("FD05","FD06")),
  make_farm("FM04","Hill View","Divya", c("FD07","FD08")))
names(farm_list) <- sapply(farm_list, `[[`, "id")
str(farm_list[["FM01"]])
sapply(farm_list, function(f) f$manager)

# ---- 6.4 Converting Records into a Table ----
farm_df <- do.call(rbind, lapply(farm_list, function(f)
  data.frame(farm_id=f$id, farm_name=f$name,
             manager=f$manager, field_id=f$fields)))
rownames(farm_df) <- NULL
print_table(farm_df)

# ---- 6.5 Factors for Categories ----
crop <- factor(c("Rice","Rice","Maize","Cotton",
                 "Groundnut","Maize","Rice","Cotton"))
soil <- factor(c("Clay","Clay","Loam","Loam",
                 "Sandy","Loam","Clay","Sandy"))
stage <- factor(c("Vegetative","Flowering","Vegetative",
  "Flowering","Sowing","Maturity","Vegetative","Flowering"),
  levels=c("Sowing","Vegetative","Flowering","Maturity"),
  ordered=TRUE)
levels(crop)
as.integer(crop)
table(stage)

# ---- 6.5.1 Controlling Levels ----
trial <- crop
trial[1] <- "Millet"
is.na(trial[1])
levels(trial) <- c(levels(trial), "Millet")
trial[1] <- "Millet"
as.character(trial[1])

# ---- 6.6 The Field Register ----
register <- data.frame(field_id,
  area_ha=c(1.2,0.8,2.0,1.5,0.9,1.1,1.8,1.4),
  crop, soil, stage, min_moist=threshold)
register <- merge(farm_df, register, by="field_id")
print_table(register[, c("field_id","farm_name","area_ha",
                         "crop","soil","stage")])

# ---- 6.7 From Array to Data Frame ----
long <- as.data.frame.table(clean, responseName="value")
nrow(long)
wide <- reshape(long, direction="wide", timevar="variable",
  idvar=c("field","date","session"))
names(wide) <- sub("value.", "", names(wide), fixed=TRUE)
names(wide)[1] <- "field_id"
wide$field_id <- as.character(wide$field_id)
wide$date <- as.Date(as.character(wide$date))
dim(wide)
print_table(head(wide, 6))

# ---- 6.8 Building the Master Table ----
master <- merge(wide, register, by="field_id")
master <- master[order(master$field_id, master$date,
                       master$session), ]
checks <- c(rows_kept = nrow(master) == nrow(wide),
  no_duplicates = !any(duplicated(
    master[, c("field_id","date","session")])),
  farm_known = !any(is.na(master$farm_id)))
checks
colSums(is.na(master[, variables]))

# ---- 6.9 Derived Variables ----
master$status <- factor(
  ifelse(master$moisture < master$min_moist, "Low", "OK"),
  levels=c("Low","OK"))
table(master$status, useNA="ifany")
round(prop.table(table(master$crop, master$status), 1), 2)

# ---- 6.10 Filtering and Sorting ----
dry <- subset(master, date == max(date) &
  session == "Evening" & status == "Low",
  select=c(field_id, farm_name, manager, crop,
           moisture, min_moist))
dry$shortfall <- round(dry$min_moist - dry$moisture, 1)
print_table(dry[order(-dry$shortfall), ])

# ---- 6.11 Grouped Summaries ----
crop_sum <- aggregate(cbind(moisture, temp_c, humidity) ~ crop,
  data=master, FUN=mean)
crop_sum[, -1] <- round(crop_sum[, -1], 2)
print_table(crop_sum)
area <- aggregate(area_ha ~ farm_name, data=register, FUN=sum)
print_table(area)

low_count <- with(master, tapply(status == "Low",
  list(farm_name, session), sum, na.rm=TRUE))
low_count

# ---- 6.12 Graphical Summary ----
png("t6fig1.png", width=1500, height=900, res=200)
par(family="serif", mar=c(4,4,1,1))
boxplot(moisture ~ crop, data=master, col="white",
        border="black", xlab="Crop", ylab="Soil moisture (%)")
invisible(dev.off())

# ---- 6.13 Saving the Results ----
write.csv(master, "master_table.csv", row.names=FALSE)
back <- read.csv("master_table.csv", stringsAsFactors=TRUE)
dim(back)
is.ordered(back$stage)
saveRDS(master, "master_table.rds")
is.ordered(readRDS("master_table.rds")$stage)
