
##########################################################
## one-off analysis: maximal change, warming or cooling ##
##########################################################

# base::load("~/tmp/LCI_noaa/cache/ctdwallSetup.RData")  # from CTDwall-setup.R
poAll <- readRDS("~/tmp/LCI_noaa/cache/ctd_castAnomalies.rds")
base::load("~/tmp/LCI_noaa/cache/ctd_anomalies.RData")  # from CTD_anomaly-helpers.R
stn <- read.csv("~/GISdata/LCI/MasterStationLocations.csv")
stn$Line <- factor(stn$Line)


# T96t <- subset (poAll, Match_Name=="9_6") |>
depthTH <- 120

T96t <- subset (poAll, Match_Name=="AlongBay_7") |>
  dplyr::rename(timeStamp=isoTime) |>
  dplyr::arrange(timeStamp)
T96 <- aggregate(Temperature_ITS90_DegC~timeStamp,
    subset=Depth.saltwater..m. > depthTH, data=T96t, FUN=mean, na.rm=TRUE)
T96$month <- as.numeric(format(T96$timeStamp, "%m"))
T96$anT <- aggregate(an_Temperature_ITS90_DegC~timeStamp,
    subset=Depth.saltwater..m. > depthTH, data=T96t, FUN=mean, na.rm=TRUE)$an_Temperature_ITS90_DegC

T96$dT <- c(NA, diff(T96$timeStamp, units="days"))
T96 <- subset(T96, dT > 1)
T96$dTemp <- c(NA, diff(T96$Temperature_ITS90_DegC))
T96$dATemp <- c(NA, diff(T96$anT))
T96$dT <- c(NA, diff(T96$timeStamp, units="days"))/30

T96$dTemp_month <- T96$dTemp/T96$dT
T96$dATemp_month <- T96$dATemp/T96$dT
T96[which.max(T96$dATemp_month),]
T96[which.min(T96$dATemp_month),]

plot(dTemp_month~month, T96); abline(h=0)
plot(dATemp_month~month, T96); abline(h=0)

plot(dATemp_month~timeStamp, T96, type="l")
lines(anT~timeStamp, T96, col="red")

hist(T96$dATemp_month, breaks=10, sub=paste("N =", nrow(T96)),
  main="AlongBay-7, ≥120 m", xlab="Temperature [°C] change in 30 days")
sd(T96$dATemp_month, na.rm=TRUE)
quantile(T96$dATemp_month, na.rm=TRUE, probs = c(0.1, 0.9))
