options(scipen = 999)
# Enable debug mode for a function
debug(ls)
# Exit debug mode after testing
undebug(ls)

#rm(list = ls())       # Clear all variables
graphics.off()        # Close all plots
cat("\014")           # Clear console

if (!require(plotly)) install.packages("plotly", quietly = TRUE, dependencies = TRUE)
#if (!requireNamespace("reticulate", quietly = TRUE)) install.packages("reticulate")
library(plotly)
# library(dplyr)
#reticulate::py_install("kaleido", pip = TRUE)

load_csv_safe <- function(file_path) {
  if (!file.exists(file_path)) {
    stop(paste("Error: File not found at", file_path))
  }
  
  tryCatch({
    data <- read.csv(
      file = file_path,
      header = TRUE,        # First row contains column names
      sep = ",",            # CSV delimiter
      stringsAsFactors = FALSE, # Avoid automatic factor conversion
      fileEncoding = "UTF-8"    # Handle encoding issues
    )
    message("CSV loaded successfully.")
    return(data)
  }, error = function(e) {
    stop(paste("Error reading CSV:", e$message))
  })
}

find_nearest <- function(source, target) {
  # Validate inputs
  if (!is.numeric(source) || !is.numeric(target)) {
    stop("Both columns must be numeric.")
  }
  
  sapply(source, function(x) {
    if (is.na(x)) return(NA)  # Handle missing values
    diffs <- abs(target - x)
    nearest_index <- which.min(diffs)
    target[nearest_index]
  })
}

##########################################################################################################################################
if(!exists("ProjectWolfcampCSV")) {
  #Import Data
  ProjectWolfcampCSV <- load_csv_safe("C:/Users/timot/OneDrive - Texas Tech University/Classes/Spring2026/PETR5381/Project Wolfcamp/data.csv")
  head(ProjectWolfcampCSV)
  names(ProjectWolfcampCSV)
}

ProjectWolfcamp <- ProjectWolfcampCSV %>% filter(!is.na(TrueVerticalDepth) &
                                                 !is.na(ProppantperPerforatedFoot.FirstTreatmentJob.) &
                                                 !is.na(FluidperPerforatedFoot.FirstTreatmentJob.) &
                                                 !is.na(First60BOE))

APIs <- ProjectWolfcamp$API10
SurfaceHoleLatitude <- ProjectWolfcamp$SurfaceHoleLatitude.WGS84.
SurfaceHoleLongitude <- ProjectWolfcamp$SurfaceHoleLongitude.WGS84.
TrueVerticalDepth <- ProjectWolfcamp$TrueVerticalDepth
BottomHoleLatitude <- ProjectWolfcamp$BottomHoleLatitude.WGS84.
BottomHoleLongitude <- ProjectWolfcamp$BottomHoleLongitude.WGS84.

First6BOE <- ProjectWolfcamp$First6BOE
First6Gas <- ProjectWolfcamp$First6Gas
First6Oil <- ProjectWolfcamp$First6Oil
First6Water <- ProjectWolfcamp$First6Water
First12BOE <- ProjectWolfcamp$First12BOE
First12Gas <- ProjectWolfcamp$First12Gas
First12Oil <- ProjectWolfcamp$First12Oil
First12Water <- ProjectWolfcamp$First12Water
First24BOE <- ProjectWolfcamp$First24BOE
First24Gas <- ProjectWolfcamp$First24Gas
First24Oil <- ProjectWolfcamp$First24Oil
First24Water <- ProjectWolfcamp$First24Water
First60BOE <- ProjectWolfcamp$First60BOE
First60Gas <- ProjectWolfcamp$First60Gas
First60Oil <- ProjectWolfcamp$First60Oil
First60Water <- ProjectWolfcamp$First60Water

TotalProppant <- ProjectWolfcamp$TotalProppant.FirstTreatmentJob.
TotalFluid <- ProjectWolfcamp$TotalFluid.FirstTreatmentJob.

HorizontalLength <- ProjectWolfcamp$HorizontalLength

TreatmentType <- ProjectWolfcamp$TreatmentType

AvgDaysInMonth <- (365/12)


APIscolors <- rainbow(length(APIs))

##########################################################################################################################################

min_x<-10
min_y<-10
max_x<-100000
max_y<-100000

bordercol <- "#0000007F"
labelcex <- 1

cexlab <- 1.5
cexaxis <- 1.5
cexmain <- 2


#, units = "in", res = 120
png(file="C:/Users/timot/OneDrive - Texas Tech University/Classes/Spring2026/PETR5381/Project Wolfcamp/Images/WolfcampTVDMap.png",
    width=1000, height=1000)

plot(NA, NA,
     xlab="Long", ylab="Lat",
     xlim=c(min(SurfaceHoleLongitude, BottomHoleLongitude),max(SurfaceHoleLongitude, BottomHoleLongitude)),
     ylim=c(min(SurfaceHoleLatitude, BottomHoleLatitude),max(SurfaceHoleLatitude, BottomHoleLatitude)),
     xaxs = "i", yaxs = "i",
     main=paste0("Wolfcamp TVD Map"),
     cex.lab = cexlab,
     cex.axis = cexaxis,
     cex.main = cexmain) #, axes = FALSE
# main=paste0("Artificial Lift Map, API=",WellApi,", Months Produced=",dataLength)) #, axes = FALSE
grid()#nx = 5, ny = 5)

# print(paste0("#APIs ",length(APIs)))
# print(paste0("minTVDd=",min(TrueVerticalDepth)))
# print(paste0("maxTVDd=",max(TrueVerticalDepth)))

TrueVerticalDepthColors <- rainbow(5)

for (i in seq_along(APIs)) {
  
  if(TrueVerticalDepth[i] < 8980) {
    tvdColor <- TrueVerticalDepthColors[1]
  }else if(TrueVerticalDepth[i] >= 8980 && TrueVerticalDepth[i] < 9260) {
    tvdColor <- TrueVerticalDepthColors[2]
  }else if(TrueVerticalDepth[i] >= 9260 && TrueVerticalDepth[i] < 9540) {
    tvdColor <- TrueVerticalDepthColors[3]
  }else if(TrueVerticalDepth[i] >= 9540 && TrueVerticalDepth[i] < 9820) {
    tvdColor <- TrueVerticalDepthColors[4]
  }else {
    tvdColor <- TrueVerticalDepthColors[5]
  }
  
  lines(c(SurfaceHoleLongitude[i], BottomHoleLongitude[i]),
        c(SurfaceHoleLatitude[i], BottomHoleLatitude[i]),
        col = tvdColor, lwd = 2)
  
}


TVDCats <- c("TVD < 8980",
             "8980 <= TVD < 9260",
             "9260 <= TVD < 9540",
             "9540 <= TVD < 9820",
             "9820 <= TVD < 10100"
             )

legend("topleft", legend = TVDCats, col = TrueVerticalDepthColors, cex = 0.75, lty = 0, lwd = 2)

dev.off()

##########################################################################################################################################

define_regime <- function(regime_label_x, regime_label_y, regime_label, regime_x, regime_y, regime_color, border_color, regime_srt = 0) {
  polypath(regime_x, regime_y, border = border_color, col = regime_color, rule = "winding", lwd = 1)
  text(regime_label_x, regime_label_y, labels = regime_label, col = "black", cex = labelcex, font = 2, srt = regime_srt, adj = 0.5)
}

min_x<-10
min_y<-10
max_x<-100000
max_y<-100000

bordercol <- "#0000007F"
labelcex <- 1

png(file="C:/Users/timot/OneDrive - Texas Tech University/Classes/Spring2026/PETR5381/Project Wolfcamp/Images/ArtificialLiftMap.png", width=1000, height=1000)

plot(NA, NA, log = "xy",
     xlab="GLR (scf/STB)", ylab="Qliquid (STB/day)",
     xlim=c(min_x,max_x), ylim=c(min_y,max_y),
     xaxs = "i", yaxs = "i",
     main=paste0("Artificial Lift Map"),
     cex.lab = cexlab,
     cex.axis = cexaxis,
     cex.main = cexmain) #, axes = FALSE
# main=paste0("Artificial Lift Map, API=",WellApi,", Months Produced=",dataLength)) #, axes = FALSE
grid()#nx = 5, ny = 5)

#https://colordesigner.io/color-wheel
#Regimes################################################################################
text(10000, 10000, labels = "Gas Lift", col = "black", cex = labelcex, font = 2)

#ESP AND(GLR<=800,(1.33*GLR+250)<QL)
ESPx <- c(1, 1, 800, 800,7)
ESPy <- c(400, 100000, 100000, 1316,400)
ESPcolor <- rgb(0, 0, 255, 50, maxColorValue =255)
define_regime(100, 10000, "ESP", ESPx, ESPy, ESPcolor, bordercol)

#Multiple Option AND(GLR>800,GLR<1500,(1.33*GLR+250)<QL)
Multiplex <- c(800, 800, 1500, 1500)
Multipley <- c(1316, 100000, 100000, 2250)
Multiplecolor <- rgb(0, 255, 255, 50, maxColorValue =255)
define_regime(1100, 15000, "Multiple Options", Multiplex, Multipley, Multiplecolor, bordercol, 90)

#Rod Pump AND(QL<400,GLR<1200)
RodPumpx <- c(1, 1, 1200, 1200)
RodPumpy <- c(1, 400, 400, 1)
RodPumpcolor <- rgb(128, 128, 128, 50, maxColorValue =255)
define_regime(100, 100, "Rod Pump", RodPumpx, RodPumpy, RodPumpcolor, bordercol)
#rect(1, 1, 400, 1200, col = '#0000FF7F', border = "transparent")

#Intermiittent Gas Lift (IGL) & PAGL AND(QL<300,GLR<5000)
IGLx <- c(1200, 1200, 5000, 5000)
IGLy <- c(100, 300, 300, 100)
IGLcolor <- rgb(0, 255, 0, 50, maxColorValue =255)
define_regime(2500, 175, "IGL/PAGL", IGLx, IGLy, IGLcolor, bordercol)

#Plunger Lift AND(QL<300,GLR>5000)
PlungerLiftx <- c(5000, 5000, 100000, 100000)
PlungerLifty <- c(100, 300, 300, 100)
PlungerLiftcolor <- rgb(255, 255, 0, 50, maxColorValue =255)
define_regime(20000, 175, "Plunger Lift", PlungerLiftx, PlungerLifty, PlungerLiftcolor, bordercol)

#MultiOption Plunger Lift
MultiOptionPlungerLiftx <- c(1200, 1200, 100000, 100000)
MultiOptionPlungerLifty <- c(300, 700, 700, 300)
MultiOptionPlungerLiftcolor <- rgb(160, 32, 240, 50, maxColorValue =255)
define_regime(10000, 450, "Multiple Options", MultiOptionPlungerLiftx, MultiOptionPlungerLifty, MultiOptionPlungerLiftcolor, bordercol)

#GAPL AND(QL<100,GLR<10000)
GAPLx <- c(1200, 1200, 100000, 100000)
GAPLy <- c(1, 100, 100, 1)
GAPLcolor <- rgb(255, 0, 0, 50, maxColorValue =255)
define_regime(10000, 35, "GAPL", GAPLx, GAPLy, GAPLcolor, bordercol)


ESP_Eff_offset <- 92500
ESP_Eff_cex <- 0.5

text(272, ESP_Eff_offset, labels = "ESP GVF Head Degradation ", col = "black", cex = ESP_Eff_cex, font = 2, srt = 0, adj = 1)
text(272, ESP_Eff_offset, labels = " 95%", col = "black", cex = ESP_Eff_cex, font = 2, srt = 0, adj = 0)
lines(c(272,272), c(80000,100000), col = "black", lwd = 1)
text(543, ESP_Eff_offset, labels = " 90%", col = "black", cex = ESP_Eff_cex, font = 2, srt = 0, adj = 0)
lines(c(543,543), c(80000,100000), col = "black", lwd = 1)
text(815, ESP_Eff_offset, labels = " 85%", col = "black", cex = ESP_Eff_cex, font = 2, srt = 0, adj = 0)
lines(c(815,815), c(80000,100000), col = "black", lwd = 1)
text(1086, ESP_Eff_offset, labels = " 80%", col = "black", cex = ESP_Eff_cex, font = 2, srt = 0, adj = 0)
lines(c(1086,1086), c(80000,100000), col = "black", lwd = 1)
text(1820, ESP_Eff_offset, labels = "Gas Lock", col = "black", cex = ESP_Eff_cex, font = 2, srt = 0, adj = 0.5)
lines(c(1358,1358), c(80000,100000), col = "black", lwd = 1)
lines(c(2282,2282), c(80000,100000), col = "black", lwd = 1)

text(10, 700, labels = " ESP Eff", col = "black", cex = ESP_Eff_cex, font = 2, srt = 0, adj = 0)
text(11, 300, labels = " 30%", col = "black", cex = ESP_Eff_cex, font = 2, srt = 0, adj = 0)
lines(c(1,11), c(300,300), col = "black", lwd = 1)
text(11, 400, labels = " 36%", col = "black", cex = ESP_Eff_cex, font = 2, srt = 0, adj = 0)
lines(c(1,11), c(400,400), col = "black", lwd = 1)
text(11, 500, labels = " 44%", col = "black", cex = ESP_Eff_cex, font = 2, srt = 0, adj = 0)
lines(c(1,11), c(500,500), col = "black", lwd = 1)
text(11, 600, labels = " 48%", col = "black", cex = ESP_Eff_cex, font = 2, srt = 0, adj = 0)
lines(c(1,11), c(600,600), col = "black", lwd = 1)



for (i in seq_along(APIs)) {
  
  # ProductionBOE <- c(First6BOE[i],First12BOE[i],First24BOE[i],First60BOE[i])
  ProductionGas <- c(1000*First6Gas[i]/6,1000*First12Gas[i]/12,1000*First24Gas[i]/24,1000*First60Gas[i]/60)
  ProductionOil <- c(First6Oil[i]/6,First12Oil[i]/12,First24Oil[i]/24,First60Oil[i]/60)
  ProductionWater <- c(First6Water[i]/6,First12Water[i]/12,First24Water[i]/24,First60Water[i]/60)
  
  
  Qliquid <- (ProductionOil + ProductionWater)/AvgDaysInMonth
  GLR <- (ProductionGas/AvgDaysInMonth) / Qliquid
  

  # points(plot_x, plot_y, col = colors[color_index], lwd = 1, cex = 0.75)
  lines(GLR, Qliquid, col = APIscolors[i], lwd = 2)
  
  
  
  # text(plot_x[1], plot_y[1], labels = paste0("Ly=", HorizontalLengths[k], "ft"), col = "black", cex = 1, font = 1, srt = 0, adj = 1)
  #text(plot_x[1], plot_y[1], labels = paste0("N*Xf=", round((Ly/FractureSpacings[i]),0)), col = "black", cex = 1, font = 1, srt = 0, adj = 1)
}
dev.off()

#HorizontalLength#########################################################################################################################################
png(file="C:/Users/timot/OneDrive - Texas Tech University/Classes/Spring2026/PETR5381/Project Wolfcamp/Images/CumulativeBOEperft@60MonthsvsTotalProppant.png",
    width=1500, height=1000)
plot(NA, NA,
     xlab="Total Proppant, lbm/ft", ylab="Cumulative BOE/ft",
     xlim=c(0,max(TotalProppant/HorizontalLength)), ylim=c(0,max(First60BOE/HorizontalLength)),
     xaxs = "i", yaxs = "i",
     main=paste0("Cumulative BOE/ft @ 60 Months vs Total Proppant"),
     cex.lab = cexlab,
     cex.axis = cexaxis,
     cex.main = cexmain)
grid()

for (i in seq_along(APIs)) {
  points(TotalProppant[i]/HorizontalLength[i], First60BOE[i]/HorizontalLength[i], col = APIscolors[i], pch = 19, lwd = 1, cex = 4)
}
dev.off()

#HorizontalLength#########################################################################################################################################
png(file="C:/Users/timot/OneDrive - Texas Tech University/Classes/Spring2026/PETR5381/Project Wolfcamp/Images/CumulativeBOEperft@60MonthsvsTotalFluid.png",
    width=1500, height=1000)
plot(NA, NA,
     xlab="Total Fluid, bbl/ft", ylab="Cumulative BOE/ft",
     xlim=c(0,max(TotalFluid/HorizontalLength)), ylim=c(0,max(First60BOE/HorizontalLength)),
     xaxs = "i", yaxs = "i",
     main=paste0("Cumulative BOE/ft @ 60 Months vs Total Fluid"),
     cex.lab = cexlab,
     cex.axis = cexaxis,
     cex.main = cexmain)
grid()

for (i in seq_along(APIs)) {
  points(TotalFluid[i]/HorizontalLength[i], First60BOE[i]/HorizontalLength[i], col = APIscolors[i], pch = 19, lwd = 1, cex = 4)
}
dev.off()

##########################################################################################################################################
png(file="C:/Users/timot/OneDrive - Texas Tech University/Classes/Spring2026/PETR5381/Project Wolfcamp/Images/CumulativeBOE@60MonthsvsTotalProppant.png",
    width=1500, height=1000)
plot(NA, NA,
     xlab="Total Proppant, lbm", ylab="Cumulative BOE",
     xlim=c(0,max(TotalProppant)), ylim=c(0,max(First60BOE)),
     xaxs = "i", yaxs = "i",
     main=paste0("Cumulative BOE @ 60 Months vs Total Proppant"),
     cex.lab = cexlab,
     cex.axis = cexaxis,
     cex.main = cexmain)
grid()

for (i in seq_along(APIs)) {
  points(TotalProppant[i], First60BOE[i], col = APIscolors[i], pch = 19, lwd = 1, cex = 4)
}
dev.off()

##########################################################################################################################################
png(file="C:/Users/timot/OneDrive - Texas Tech University/Classes/Spring2026/PETR5381/Project Wolfcamp/Images/CumulativeBOE@60MonthsvsTotalFluid.png",
    width=1500, height=1000)
plot(NA, NA,
     xlab="Total Fluid, bbl", ylab="Cumulative BOE",
     xlim=c(0,max(TotalFluid)), ylim=c(0,max(First60BOE)),
     xaxs = "i", yaxs = "i",
     main=paste0("Cumulative BOE @ 60 Months vs Total Fluid"),
     cex.lab = cexlab,
     cex.axis = cexaxis,
     cex.main = cexmain)
grid()

for (i in seq_along(APIs)) {
  points(TotalFluid[i], First60BOE[i], col = APIscolors[i], pch = 19, lwd = 1, cex = 4)
}
dev.off()

##########################################################################################################################################
png(file="C:/Users/timot/OneDrive - Texas Tech University/Classes/Spring2026/PETR5381/Project Wolfcamp/Images/First60MonthsBOEperftvsTreatmentType.png",
    width=1500, height=1000)
data <- data.frame(
  First60BOE = First60BOE/HorizontalLength,
  TreatmentType = TreatmentType
)

boxplot(First60BOE ~ TreatmentType, data = data,
        main = "First 60 Months BOE/ft vs Treatment Type",
        xlab = "Treatment Type",
        ylab = "BOE/ft",
        col = "red",
        las = 1,
        cex.lab = cexlab,
        cex.axis = cexaxis,
        cex.main = cexmain)
dev.off()

##########################################################################################################################################
png(file="C:/Users/timot/OneDrive - Texas Tech University/Classes/Spring2026/PETR5381/Project Wolfcamp/Images/First60MonthsBOEvsTreatmentType.png",
    width=1500, height=1000)
data <- data.frame(
  First60BOE = First60BOE,
  TreatmentType = TreatmentType
)

boxplot(First60BOE ~ TreatmentType, data = data,
        main = "First 60 Months BOE vs Treatment Type",
        xlab = "Treatment Type",
        ylab = "BOE",
        col = "red",
        cex.lab = cexlab,
        cex.axis = cexaxis,
        cex.main = cexmain)
dev.off()

##########################################################################################################################################

# ProjectWolfcampData <- data.frame(Latitude = latitude,
#                                   Longitude = longitude,
#                                   TVD = tvd)


# PeakBOEPlot <- plot_ly(ProjectWolfcamp,
#              x = x, y = z,
#              type = "scatter",
#              mode = "markers",
#              color = ~ProjectWolfcamp$Peak.BOE,
#              colors = colorRampPalette(c("green", "blue", "red"))(10)) %>%
#   layout(title = "Wolfcamp TVD vs Peak BOE",
#          xaxis = list(title = "Longitude"),
#          yaxis = list(title = "TVD", autorange = "reversed"))
# 
# PeakBOEPlot

EURFullBOEPlot <- plot_ly(ProjectWolfcamp,
        x = SurfaceHoleLongitude, y = TrueVerticalDepth,
        type = "scatter",
        marker = list(size = 10),
        mode = "markers",
        color = ~First60BOE,
        colors = colorRampPalette(c("green", "blue", "red"))(10)) %>%
  layout(title = "Wolfcamp TVD vs First60BOE",
         xaxis = list(title = "Longitude"),
         yaxis = list(title = "TVD", autorange = "reversed"))

EURFullBOEPlot
#tmp <- tempfile(fileext = "C:/Users/timot/OneDrive - Texas Tech University/Classes/Spring2026/PETR5381/Project Wolfcamp/Images/EURFullBOEPlot.png")
#save_image(EURFullBOEPlot, tmp, width=1000, height=1000)

  # 
  # layout(title = "Wolfcamp TVD",
  #        scene = list(xaxis = list(title = "Longitude", autorange = "reversed"),
  #                     yaxis = list(title = "Latitude", autorange = "reversed")
  #                     ))
#zaxis = list(title = "TVD", autorange = "reversed")
# Display the 3D scatter plot


print("Done!")

