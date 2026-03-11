# This script analyzes Cryologger GVT velocities of Abramov glacier.
# It produces one multipage PDF with plots for each GVT unit.
Sys.setlocale(category = "LC_TIME", locale = "en_US.UTF-8")

library(egg)
library(faux)
library(GGally)
library(ggplot2)
library(ggrepel)
library(ggpubr)
library(ggtext)
library(grid)
library(matrixStats)
library(reshape2)
library(sf)
library(terra)
library(zoo)
invisible(sapply(file.path("functions", list.files("functions")), source))

set.seed(1)


func_do_analysis()
