
#input data
# Define the structure with consistent number of elements in HR, LCI, and UCI columns
rrs <- structure(
  list(
    hr = c(NA, NA,  NA, NA, 1.35, 1.34, 1.14, 1.06, 1.00, NA, NA, 1.20, 1.17, 1.25, 1.04, 1.00, NA, NA, 0.90, 0.65, 1.65, 1.95, 1.00, NA, NA),
    lci = c(NA, NA, NA, NA, 1.23, 1.22, 1.06, 0.96, 1.00, NA, NA, 1.04, 1.04, 1.12, 0.96, 1.00, NA, NA, 0.79, 0.56, 1.52, 1.34, 1.00, NA, NA),
    uci = c(NA, NA, NA, NA, 1.49, 1.47, 1.23, 1.18, 1.00, NA, NA, 1.38, 1.31, 1.38, 1.12, 1.00, NA, NA, 1.02, 0.74, 1.80, 2.85, 1.00, NA, NA)
  ),
  .Names = c("HR", "LCI", "UCI"),
  row.names = c(NA, -25L),
  class = "data.frame"
)

hd<- structure(
  list(
    hr = c(NA, NA,  NA, NA, 1.39, 1.37, 1.15, 1.05, 1.00, NA, NA, 1.20, 1.22, 1.26, 1.01, 1.00, NA, NA, 0.86, 0.62, 1.66, 1.81, 1.00, NA, NA),
    lci = c(NA, NA, NA, NA, 1.24, 1.23, 1.05, 0.93, 1.00, NA, NA, 1.01, 1.07, 1.12, 0.92, 1.00, NA, NA, 0.74, 0.52, 1.50, 1.14, 1.00, NA, NA),
    uci = c(NA, NA, NA, NA, 1.57, 1.53, 1.26, 1.18, 1.00, NA, NA, 1.42, 1.39, 1.43, 1.10, 1.00, NA, NA, 1.01, 0.73, 1.84, 2.87, 1.00, NA, NA)
  ),
  .Names = c("HR", "LCI", "UCI"),
  row.names = c(NA, -25L),
  class = "data.frame"
)
# Display the corrected data frame
hd

crvd <- structure(
  list(
    hr = c(NA, NA,  NA, NA, 1.34, 1.24, 1.15, 1.05, 1.00, NA, NA, 1.25, 1.00, 1.22, 1.05, 1.00, NA, NA, 0.91, 0.76, 1.61, 2.46, 1.00, NA, NA),
    lci = c(NA, NA, NA, NA, 1.09, 1.00, 0.98, 0.84, 1.00, NA, NA, 0.93, 0.77, 0.97, 0.89, 1.00, NA, NA, 0.69, 0.58, 1.33, 1.17, 1.00, NA, NA),
    uci = c(NA, NA, NA, NA, 1.66, 1.52, 1.35, 1.31, 1.00, NA, NA, 1.69, 1.31, 1.53, 1.24, 1.00, NA, NA, 1.20, 1.01, 1.94, 5.18, 1.00, NA, NA)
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
       hr = c(NA, NA, NA, NA, 1.20, 1.06, 1.24, 1.00,NA,NA,1.16, 1.03, 1.33, 1.00,NA,NA,1.38, 1.07, 1.10, 1.00, NA, NA),
    lci = c(NA, NA, NA, NA, 1.06, 0.93, 1.11, 1.00,NA,NA,1.00, 0.88, 1.16, 1.00,NA,NA,1.07, 0.81, 0.84, 1.00, NA, NA),
    uci = c(NA, NA, NA, NA, 1.35, 1.21, 1.40, 1.00,NA,NA,1.35, 1.21, 1.52, 1.00,NA,NA,1.77, 1.43, 1.44, 1.00, NA, NA)
  ),
  .Names = c("HR", "LCI", "UCI"),
  row.names = c(NA, -22L),
  class = "data.frame"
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
    "1.20 (1.06-1.35)",  
    "1.06 (0.93-1.21)", 
    "1.24 (1.11-1.40)", 
    "1.00 (Ref)", 
    "", "",
    "1.16 (1.00-1.35)", 
    "1.03 (0.88-1.21)", 
    "1.33 (1.16-1.52)",  
    "1.00 (Ref)",
    "", "", 
    "1.38 (1.07-1.77)", 
    "1.07 (0.81-1.43)",
    "1.10 (0.84-1.44)",
    "1.00 (Ref)",
    "",""
  )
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
    "1.35 (1.23-1.49)", 
    "1.34 (1.22-1.47)", 
    "1.14 (1.06-1.23)",  
    "1.06 (0.96-1.18)", 
    "1.00 (Ref)",
    "p-trend <0.001", "", 
    "1.20 (1.04-1.38)", 
    "1.17 (1.04-1.31)",
    "1.25 (1.12-1.38)",
    "1.04 (0.96-1.12)",
    "1.00 (Ref)",
    "","",
    "0.90 (0.79-1.02)",  
    "0.65 (0.56-0.74)", 
    "1.65 (1.52-1.80)", 
    "1.95 (1.34-2.85)", 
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
    "1.39 (1.24-1.57)",
    "1.37 (1.23-1.53)",
    "1.15 (1.05-1.26)",
    "1.05 (0.93-1.18)",
    "1.00 (Ref)",
    "p-trend <0.001", "",
    "1.20 (1.01-1.42)",
    "1.22 (1.07-1.39)",
    "1.26 (1.12-1.43)",
    "1.01 (0.92-1.10)",
    "1.00 (Ref)",
    "","",
    "0.86 (0.74-1.01)",
    "0.62 (0.52-0.73)",
    "1.66 (1.50-1.84)",
    "1.81 (1.14-2.87)",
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
    "1.34 (1.09-1.66)",
    "1.24 (1.00-1.52)",
    "1.15 (0.98-1.35)",
    "1.05 (0.84-1.31)",
    "1.00 (Ref)",
    "p-trend = 0.002", "",
    "1.25 (0.93-1.69)",
    "1.00 (0.77-1.31)",
    "1.22 (0.97-1.53)",
    "1.05 (0.89-1.24)",
    "1.00 (Ref)",
    "", "",
    "0.91 (0.69-1.20)",
    "0.76 (0.58-1.01)",
    "1.61 (1.33-1.94)",
    "2.46 (1.17-5.18)",
    "1.00 (Ref)",
    "", ""
  )
)

library(forestplot)
setwd("C:\\Users\\zakariz1\\Downloads\\CVD\\Results Outputs")

tiff("Figure1_CVD_2026_06_16.tiff", res = 300, width=11,  units = 'in',height=8)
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

tiff("Figure2_HD_2026_06_16.tiff", res = 300, width=11,  units = 'in',height=8)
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

tiff("Figure3_CRVD_2026_06_16.tiff", res = 300, width=11,  units = 'in',height=8)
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


tiff("Figure4_comb_2026_06_16.tiff", res = 300, width=11,  units = 'in',height=8)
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

library(magick)

# Read in the images
img1 <- image_read("Figure1_CVD_2026_06_16.tiff")
img2 <- image_read("Figure2_HD_2026_06_16.tiff")
img3 <- image_read("Figure3_CRVD_2026_06_16.tiff")
img4 <- image_read("Figure4_comb_2026_06_16.tiff")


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


# spacer <- image_blank(width = 200, height = image_info(row1)$height, color = "white")
# row1 <- image_append(c(img1, spacer, img2))
# row2 <- image_append(c(img3, spacer, img4))
# combined <- image_append(c(row1, row2), stack = TRUE)
                           
                           
# Save the combined poster
# image_write(combined, "C:\\Users\\zakariz1\\Downloads\\CVD\\Results Outputs\\Combined_manuscript_updated_2026_08_05.tiff", format = "tiff",
#             density = "350x350")

image_write(combined, path = "C:\\Users\\zakariz1\\Downloads\\CVD\\Results Outputs\\Combined_Figure_JCI.pdf",
  format = "pdf",
  density = "350x350"
)

# Save combined as png first
image_write(combined, "Combined_Figure.png", format = "png")


pdf("Combined_Figure.pdf", width = 11, height = 8)
grid::grid.raster(png::readPNG("Combined_Figure.png"))
dev.off()


