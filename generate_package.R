##########################################################################################
# DIRECTORIES
##########################################################################################
# R CMD check rsnp
# R CMD Rd2pdf rsnp
# R CMD build rsnp --resave-data
# .rs.restartR()
library(devtools)
library(roxygen2)
rm(list = ls())
graphics.off()
cat("\014")
##########################################################################################
# FUNCTIONS PACKAGE
##########################################################################################
directory <- dirname(rstudioapi::getActiveDocumentContext()$path)
setwd(directory)
# usethis::create_package("rsnp")
document()
if ("rsnp" %in% loadedNamespaces()) unloadNamespace("rsnp") # an old version still loaded would make the reinstalled one look corrupt
if ("rsnp" %in% rownames(installed.packages())) remove.packages("rsnp")
install()
library(rsnp)

pkgdown::build_site(getwd())
system("R CMD Rd2pdf . --force --no-preview --output=rsnp.pdf")
if (.Platform$OS.type == "windows") shell.exec("rsnp.pdf") else system("evince rsnp.pdf")
system("R CMD build . --resave-data")

plot_normal(size=7)

standard_normal_scales_data()
