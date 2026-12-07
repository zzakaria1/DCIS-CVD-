
library(forestplot)
library(magick)

#input data
# Define the structure with consistent number of elements in HR, LCI, and UCI columns
rrs <- structure(
  list(
    hr = c(NA, NA,  NA, NA, 1.29, 1.28, 1.11, 1.04, 1.00, NA, NA, 1.16, 1.16, 1.20, 1.02, 1.00, NA, NA, 0.92, 0.70, 1.59, 1.79, 1.00, NA, NA),
    lci = c(NA, NA, NA, NA, 1.17, 1.16, 1.03, 0.94, 1.00, NA, NA, 1.04, 1.04, 1.09, 0.95, 1.00, NA, NA, 0.81, 0.61, 1.46, 1.22, 1.00, NA, NA),
    uci = c(NA, NA, NA, NA, 1.43, 1.40, 1.20, 1.15, 1.00, NA, NA, 1.34, 1.31, 1.34, 1.11, 1.00, NA, NA, 1.04, 0.80, 1.74, 2.65, 1.00, NA, NA)
  ),
  .Names = c("HR", "LCI", "UCI"),
  row.names = c(NA, -25L),
  class = "data.frame"
)

hd<- structure(
  list(
    hr = c(NA, NA,  NA, NA, 1.33, 1.30, 1.12, 1.02, 1.00, NA, NA, 1.15, 1.21, 1.22, 0.99, 1.00, NA, NA, 0.88, 0.67, 1.59, 1.65, 1.00, NA, NA),
    lci = c(NA, NA, NA, NA, 1.18, 1.16, 1.03, 0.90, 1.00, NA, NA, 0.97, 1.06, 1.08, 0.90, 1.00, NA, NA, 0.76, 0.56, 1.44, 1.03, 1.00, NA, NA),
    uci = c(NA, NA, NA, NA, 1.50, 1.45, 1.23, 1.15, 1.00, NA, NA, 1.36, 1.39, 1.38, 1.09, 1.00, NA, NA, 1.03, 0.79, 1.76, 2.64, 1.00, NA, NA)
  ),
  .Names = c("HR", "LCI", "UCI"),
  row.names = c(NA, -25L),
  class = "data.frame"
)
# Display the corrected data frame
hd

crvd <- structure(
  list(
    hr = c(NA, NA,  NA, NA, 1.28, 1.16, 1.11, 1.02, 1.00, NA, NA, 1.22, 0.99, 1.16, 1.03, 1.00, NA, NA, 0.93, 0.84, 1.54, 2.24, 1.00, NA, NA),
    lci = c(NA, NA, NA, NA, 1.04, 0.94, 0.95, 0.82, 1.00, NA, NA, 0.90, 0.76, 0.93, 0.87, 1.00, NA, NA, 0.71, 0.63, 1.28, 1.05, 1.00, NA, NA),
    uci = c(NA, NA, NA, NA, 1.58, 1.42, 1.31, 1.27, 1.00, NA, NA, 1.64, 1.29, 1.46, 1.22, 1.00, NA, NA, 1.23, 1.11, 1.85, 4.78, 1.00, NA, NA)
  ),
  .Names = c("HR", "LCI", "UCI"),
  row.names = c(NA, -25L),
  class = "data.frame"
)
# Display the corrected data frame
crvd

#rurality income combined 
rural_out <-structure(
  list(
       hr = c(NA, NA, NA, NA, 1.20, 1.08, 1.18, 1.00,NA,NA,1.29, 1.04, 1.14, 1.00,NA,NA,1.06, 1.08, 1.36, 1.00, NA, NA),
    lci = c(NA, NA, NA, NA, 1.07, 0.94, 1.04, 1.00,NA,NA,1.12, 0.89, 0.99, 1.00,NA,NA,0.81, 0.81, 1.06, 1.00, NA, NA),
    uci = c(NA, NA, NA, NA, 1.36, 1.23, 1.34, 1.00,NA,NA,1.48, 1.22, 1.33, 1.00,NA,NA,1.40, 1.44, 1.74, 1.00, NA, NA)
  ),
  .Names = c("HR", "LCI", "UCI"),
  row.names = c(NA, -22L),
  class = "data.frame"
)


#======= Cardiovascular Diseases ===========#
# Input formatting/labels
tabtext <- cbind(
  c("", "Exposures", 
    "", "Median household income", 
    "  <$50,000", 
    "  $50,000 to $59,999", 
    "  $60,000 to $69,999", 
    "  $70,000 to $74,999",
    "  ≥$75,000", 
    "", "Rurality", 
    "  Rural, not adjacent to metropolitan",
    "  Rural, adjacent to metropolitan",
    "  Urban, < 250,000 residents",
    "  Urban, 250,000 to 1 million residents",
    "  Urban, > 1 million residents",
        "", "Race and ethnicity",
    "  Hispanic (All races)", 
    "  Non-Hispanic Asian American",
    "  Non-Hispanic Black", 
    "  Non-Hispanic Native Hawaiian and other Pacific Islander", 
    "  Non-Hispanic White",
    "", ""
  ),
  c(
    "", "Events",
    "", "",
    "595", 
    "664", 
    "1,319",  
    "492", 
    "1,434",
    "", "", 
    "207", 
    "333",
    "421",
    "841",
    "2,702",
    "","",
    "257",  
    "209", 
    "634", 
    "27", 
    "3,366", 
    "", ""
  ),
  c(
    "", "HR (95% CI)",
    "", "",
    "1.29 (1.17-1.43)", 
    "1.28 (1.16-1.40)", 
    "1.11 (1.03-1.20)",  
    "1.04 (0.94-1.15)", 
    "1.00 (Ref)",
    "p-trend <0.001", "", 
    "1.16 (1.00-1.34)", 
    "1.16 (1.04-1.31)",
    "1.20 (1.09-1.34)",
    "1.02 (0.95-1.11)",
    "1.00 (Ref)",
    "","",
    "0.92 (0.81-1.04)",  
    "0.70 (0.61-0.80)", 
    "1.59 (1.46-1.74)", 
    "1.79 (1.22-2.65)", 
    "1.00 (Ref)", 
    "", ""
  )
)
#======= Heart Disease ===========#
tabtext_hd <- cbind(
  c("", "Exposures", 
    "", "Median household income", 
    "  <$50,000", 
    "  $50,000 to $59,999", 
    "  $60,000 to $69,999", 
    "  $70,000 to $74,999",
    "  ≥$75,000", 
    "", "Rurality", 
    "  Rural, not adjacent to metropolitan",
    "  Rural, adjacent to metropolitan",
    "  Urban, < 250,000 residents",
    "  Urban, 250,000 to 1 million residents",
    "  Urban, > 1 million residents",
    "", "Race and ethnicity",
    "  Hispanic (All races)", 
    "  Non-Hispanic Asian American",
    "  Non-Hispanic Black", 
    "  Non-Hispanic Native Hawaiian and other Pacific Islander", 
    "  Non-Hispanic White",
    "", ""
  ),
  c(
    "", "Events",
    "", "",
    "433", 
    "478", 
    "935",  
    "340", 
    "1,004",
    "", "", 
    "146", 
    "247",
    "304",
    "577",
    "1,916",
    "", "",
    "177",  
    "143", 
    "455", 
    "18", 
    "2,389", 
    "", ""
  ),
  c(
    "", "HR (95% CI)",
    "", "",
    "1.33 (1.18-1.50)",
    "1.30 (1.16-1.45)",
    "1.12 (1.03-1.23)",
    "1.02 (0.90-1.15)",
    "1.00 (Ref)",
    "p-trend <0.001", "",
    "1.15 (0.97-1.36)",
    "1.21 (1.06-1.39)",
    "1.22 (1.08-1.38)",
    "0.99 (0.90-1.09)",
    "1.00 (Ref)",
    "","",
    "0.88 (0.76-1.03)",
    "0.67 (0.56-0.79)",
    "1.59 (1.44-1.76)",
    "1.65 (1.03-2.64)",
    "1.00 (Ref)",
    "", ""
  )
)
# Print the table
tabtext_hd

#======= Cerebrovascular Disease ===========#
tabtext_crvd <- cbind(
  c("", "Exposures", 
    "", "Median household income", 
    "  <$50,000", 
    "  $50,000 to $59,999", 
    "  $60,000 to $69,999", 
    "  $70,000 to $74,999",
    "  ≥$75,000", 
    "", "Rurality", 
    "  Rural, not adjacent to metropolitan",
    "  Rural, adjacent to metropolitan",
    "  Urban, < 250,000 residents",
    "  Urban, 250,000 to 1 million residents",
    "  Urban, > 1 million residents",
    "", "Race and ethnicity",
    "  Hispanic (All races)", 
    "  Non-Hispanic Asian American",
    "  Non-Hispanic Black", 
    "  Non-Hispanic Native Hawaiian and other Pacific Islander", 
    "  Non-Hispanic White",
    "", ""
  ),
  c(
    "", "Events",
    "", "",
    "126", 
    "131", 
    "288",  
    "105", 
    "314",
    "", "", 
    "47", 
    "61",
    "88",
    "185",
    "583",
    "","",
    "55",  
    "52", 
    "130", 
    "7", 
    "718", 
    "", ""
  ),
  c(
    "", "HR (95% CI)",
    "", "",
    "1.28 (1.04-1.58)",
    "1.16 (0.94-1.42)",
    "1.11 (0.95-1.31)",
    "1.02 (0.82-1.27)",
    "1.00 (Ref)",
    "p-trend = 0.015", "",
    "1.22 (0.90-1.64)",
    "0.99 (0.76-1.29)",
    "1.16 (0.93-1.46)",
    "1.03 (0.87-1.22)",
    "1.00 (Ref)",
    "", "",
    "0.93 (0.71-1.23)",
    "0.84 (0.63-1.11)",
    "1.54 (1.28-1.85)",
    "2.24 (1.05-4.78)",
    "1.00 (Ref)",
    "", ""
  )
)



tabtext_comb <- cbind(
  c("", "Outcome", 
    "", "Cardiovascular Disease",
    "  Rural, < $50,000", 
    "  Rural, $50,000+",
    "  Urban, < $50,000",
    "  Urban, $50,000+",
    "", "Heart Disease", 
    "  Rural, < $50,000", 
    "  Rural, $50,000+",
    "  Urban, < $50,000",
    "  Urban, $50,000+",
    "", "Cerebrovascular Disease", 
    "  Rural, < $50,000", 
    "  Rural, $50,000+",
    "  Urban, < $50,000",
    "  Urban, $50,000+",
    "", ""
  ),
  c(
    "", "Events",
    "", "",
    "307",  
    "233", 
    "288", 
    "3,676", 
    "", "",
    "233", 
    "160", 
    "200",  
    "2,597", 
    "", "", 
    "57", 
    "51",
    "69",
    "787",
    "",""
  ),
  c(
    "", "HR (95% CI)",
    "", "",
    "1.20 (1.07-1.36)",  
    "1.08 (0.94-1.23)", 
    "1.18 (1.04-1.34)", 
    "1.00 (Ref)", 
    "", "",
    "1.29 (1.12-1.48)", 
    "1.04 (0.89-1.22)", 
    "1.14 (0.99-1.33)",  
    "1.00 (Ref)",
    "", "", 
    "1.06 (0.81-1.40)", 
    "1.08 (0.81-1.44)",
    "1.36 (1.06-1.74)",
    "1.00 (Ref)",
    "",""
  )
)



setwd("C:\\Users\\zakariz1\\Downloads\\CVD\\DCIS CVD\\Results Outputs")

tiff("Figure1A_CVD_sHR_2026_11_06.tiff", res = 300, width=11,  units = 'in',height=8)
forestplot(tabtext,rrs$HR,rrs$LCI, rrs$UCI,new_page=FALSE, is.summary=c(TRUE, TRUE, rep(FALSE,25)),
           graph.pos = 2,
           hrzl_lines = gpar(col="#444444"),
           xlim=c(0.5,4),
           ticks_at = c(0, 0.5, 1, 2, 4),
           xlog=TRUE,
           xlab="HR (95% CI)",
           boxsize=.35,
           ci.vertices=TRUE,
           col=fpColors(line="black", box="black"),
           txt_gp = fpTxtGp(ticks = gpar(cex=1),
                            xlab  = gpar(cex = 1))
)

# Close the pdf file
dev.off() 

tiff("Figure1B_HD_sHR_2026_11_06.tiff", res = 300, width=11,  units = 'in',height=8)
forestplot(tabtext_hd,hd$HR, hd$LCI, hd$UCI,new_page=FALSE, is.summary=c(TRUE, TRUE, rep(FALSE,25)),
           graph.pos = 2,
           hrzl_lines = gpar(col="#444444"),
           xlim=c(0.5,4),
           ticks_at = c(0.5, 1, 2, 4),
           xlog=TRUE,
           xlab="HR (95% CI)",
           boxsize=.35,
           ci.vertices=TRUE,
           col=fpColors(line="black", box="black"),
           txt_gp = fpTxtGp(ticks = gpar(cex=1),
                            xlab  = gpar(cex = 1),
                            label = gpar(cex = 1))
)
# Close the pdf file
dev.off() 

tiff("Figure1C_CRVD_sHR_2026_11_06.tiff", res = 300, width=11,  units = 'in',height=8)
forestplot(tabtext_crvd,crvd$HR, crvd$LCI, crvd$UCI,new_page=FALSE, is.summary=c(TRUE, TRUE, rep(FALSE,25)),
           graph.pos = 2,
           hrzl_lines = gpar(col="#444444"),
           xlim=c(0.5,4),
           ticks_at = c(0.5, 1, 2, 4),
           xlog=TRUE,
           xlab="HR (95% CI)",
           boxsize=.35,
           ci.vertices=TRUE,
           col=fpColors(line="black", box="black"),
           txt_gp = fpTxtGp(ticks = gpar(cex=1),
                            xlab  = gpar(cex = 1))
)
# Close the pdf file
dev.off()


tiff("Figure1D_sHR_Income_2026_11_06.tiff", res = 300, width=11,  units = 'in',height=8)
forestplot(tabtext_comb,rural_out$HR, rural_out$LCI, rural_out$UCI,new_page=FALSE, is.summary=c(TRUE, TRUE, rep(FALSE,22)),
           graph.pos = 2,
           hrzl_lines = gpar(col="#444444"),
           xlim=c(0.5,4),
           ticks_at = c(0.5, 1, 2, 4),
           xlog=TRUE,
           xlab="HR (95% CI)",
           boxsize=.35,
           ci.vertices=TRUE,
           col=fpColors(line="black", box="black"),
           txt_gp = fpTxtGp(ticks = gpar(cex=1),
                            xlab  = gpar(cex = 1))
)
# Close the pdf file
dev.off()


# Read in the images
img1 <- image_read("Figure1A_CVD_sHR_2026_11_06.tiff")
img2 <- image_read("Figure1B_HD_sHR_2026_11_06.tiff")
img3 <- image_read("Figure1C_CRVD_sHR_2026_11_06.tiff")
img4 <- image_read("Figure1D_sHR_Income_2026_11_06.tiff")


# Annotate each image with larger text labels
img1 <- image_annotate(img1, "A", size = 130, gravity = "northwest", location = "+20+20", color = "black", font = "Arial")
img2 <- image_annotate(img2, "B", size = 130, gravity = "northwest", location = "+20+20", color = "black", font = "Arial")
img3 <- image_annotate(img3, "C", size = 130, gravity = "northwest", location = "+20+20", color = "black", font = "Arial")
img4 <- image_annotate(img4, "D", size = 130, gravity = "northwest", location = "+20+20", color = "black", font = "Arial")



# Combine row 1
row1 <- image_append(c(img1, img2))
                           
# Combine row 2
row2 <- image_append(c(img3, img4))
                           
combined <- image_append(c(row1, row2), stack = TRUE)


image_write(combined, path = "C:\\Users\\zakariz1\\Downloads\\CVD\\DCIS CVD\\Results Outputs\\Figure1_sHR_2026_11_06.pdf",
  format = "pdf",
  density = "350x350"
)

# Save combined as png first
image_write(combined, "Figure1_sHR_2026_11_06.png", format = "png")


pdf("Combined_Figure.pdf", width = 11, height = 8)
grid::grid.raster(png::readPNG("Figure1_sHR_2026_11_06.png"))
dev.off()


