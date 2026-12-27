



# ============================================================
# Figure 2. Calibration plots (Recalibrated, No SMOTE)
# A: Bangladesh | B: Nepal
# Output: High-resolution TIFF, 600 DPI, LZW compression
# ============================================================

library(magick)

# 1. Input file paths
file_bd <- "E:/f drives/Machine learning based/LBW/Second Roudn Revisions/Analysis/Bangladesh/Figures/Figure_3_Calibration_Recalibrated_Bangladesh.tiff"

file_np <- "E:/f drives/Machine learning based/LBW/Second Roudn Revisions/Analysis/Figure/Figure_3_Calibration_Recalibrated_Nepal.png.tiff"

# 2. Output directory
output_dir <- "E:/f drives/Machine learning based/LBW/Second Roudn Revisions/Analysis/Revision Submit/Figures"

# Create output directory if it does not exist
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# 3. Check input files
stopifnot(file.exists(file_bd), file.exists(file_np))

# 4. Read TIFF figures
img_bd <- image_read(file_bd)
img_np <- image_read(file_np)

# 5. Resize both figures to equal dimensions
target_width <- 1800

img_bd <- image_resize(img_bd, paste0(target_width, "x"))
img_np <- image_resize(img_np, paste0(target_width, "x"))

# 6. Add panel labels
img_bd <- image_annotate(
  img_bd, "A",
  gravity = "northwest",
  location = "+35+25",
  size = 65,
  weight = 700,
  color = "black"
)

img_np <- image_annotate(
  img_np, "B",
  gravity = "northwest",
  location = "+35+25",
  size = 65,
  weight = 700,
  color = "black"
)

# 7. Arrange horizontally (A | B)
combined_figure <- image_append(
  c(img_bd, img_np),
  stack = FALSE
)

# 8. Save publication-quality TIFF
output_file <- file.path(
  output_dir,
  "Figure_2_Calibration_Recalibrated_Bangladesh_Nepal.tiff"
)

image_write(
  combined_figure,
  path = output_file,
  format = "tiff",
  compression = "lzw",
  density = "600x600"
)

# 9. Verify output
cat("Figure successfully saved!\n")
cat("Output:", output_file, "\n")
cat("Dimensions:", image_info(combined_figure)$width,
    "x", image_info(combined_figure)$height, "pixels\n")
cat("Resolution: 600 DPI\n")
cat("Compression: LZW\n")





# ============================================================
# Figure 3. Decision Curve Analysis (DCA)
# A: Bangladesh | B: Nepal
# Output: TIFF, 600 DPI, LZW compression
# ============================================================

library(magick)

# 1. Input file paths
file_bd <- "E:/f drives/Machine learning based/LBW/Second Roudn Revisions/Analysis/Bangladesh/Figures/Figure_4_DCA_Bangladesh.tiff"

file_np <- "E:/f drives/Machine learning based/LBW/Second Roudn Revisions/Analysis/Figure/Figure_4_DCA_Nepal.tiff"

# 2. Output directory
output_dir <- "E:/f drives/Machine learning based/LBW/Second Roudn Revisions/Analysis/Revision Submit/Figures"

# 3. Create output directory
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# 4. Check input files
stopifnot(file.exists(file_bd), file.exists(file_np))

# 5. Read figures
img_bd <- image_read(file_bd)
img_np <- image_read(file_np)

# 6. Resize to equal width
target_width <- 1800

img_bd <- image_resize(img_bd, paste0(target_width, "x"))
img_np <- image_resize(img_np, paste0(target_width, "x"))

# 7. Add panel labels
img_bd <- image_annotate(
  img_bd, "A",
  gravity = "northwest",
  location = "+35+25",
  size = 65,
  weight = 700,
  color = "black"
)

img_np <- image_annotate(
  img_np, "B",
  gravity = "northwest",
  location = "+35+25",
  size = 65,
  weight = 700,
  color = "black"
)

# 8. Combine horizontally (A | B)
combined_figure <- image_append(
  c(img_bd, img_np),
  stack = FALSE
)

# 9. Output filename
output_file <- file.path(
  output_dir,
  "Figure_3_DCA_Bangladesh_Nepal.tiff"
)

# 10. Save high-resolution TIFF
image_write(
  combined_figure,
  path = output_file,
  format = "tiff",
  compression = "lzw",
  density = "600x600"
)

# 11. Verify output
cat("Figure 3 successfully saved!\n")
cat("Output:", output_file, "\n")
cat("Dimensions:",
    image_info(combined_figure)$width, "x",
    image_info(combined_figure)$height, "pixels\n")
cat("Resolution: 600 DPI\n")
cat("Compression: LZW\n")



















library(magick)

# --- 1. Input files ---
file_bd <- "E:/f drives/Machine learning based/LBW/Second Roudn Revisions/Analysis/Bangladesh/Figures/Figure_5_SHAP_XGBoost_Bangladesh.tiff"

file_np <- "E:/f drives/Machine learning based/LBW/Second Roudn Revisions/Analysis/Figure/Figure_5_SHAP_XGBoost_Nepal.tiff"

# --- 2. Output directory ---
output_dir <- "E:/f drives/Machine learning based/LBW/Second Roudn Revisions/Analysis/Revision Submit/Figures"

if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# --- 3. Check input files ---
stopifnot(file.exists(file_bd), file.exists(file_np))

# --- 4. Read TIFF figures ---
img_bd <- image_read(file_bd)
img_np <- image_read(file_np)

# --- 5. Resize both figures to equal width ---
target_width <- 1800

img_bd <- image_resize(img_bd, paste0(target_width, "x"))
img_np <- image_resize(img_np, paste0(target_width, "x"))

# --- 6. Add panel labels ---
img_bd <- image_annotate(
  img_bd, "A",
  gravity = "northwest",
  location = "+35+25",
  size = 65,
  weight = 700,
  color = "black"
)

img_np <- image_annotate(
  img_np, "B",
  gravity = "northwest",
  location = "+35+25",
  size = 65,
  weight = 700,
  color = "black"
)

# --- 7. Combine horizontally (A | B) ---
combined_figure <- image_append(
  c(img_bd, img_np),
  stack = FALSE
)

# --- 8. Save final TIFF (600 DPI, LZW compression) ---
output_file <- file.path(
  output_dir,
  "Figure_4_SHAP_XGBoost_Bangladesh_Nepal.tiff"
)

image_write(
  combined_figure,
  path = output_file,
  format = "tiff",
  compression = "lzw",
  density = "600x600"
)

# --- 9. Confirm output ---
cat("Combined Figure 4 saved successfully!\n")
cat("Output:", output_file, "\n")
print(image_info(combined_figure))






library(magick)

# --- 1. Input files ---
file_bd <- "E:/f drives/Machine learning based/LBW/Second Roudn Revisions/Analysis/Bangladesh/Figures/Figure_6_Boruta_Feature_Selection_Bangladesh.tiff"

file_np <- "E:/f drives/Machine learning based/LBW/Second Roudn Revisions/Analysis/Figure/Figure_6_Boruta_Feature_Selection_Nepal.tiff"

# --- 2. Output directory ---
output_dir <- "E:/f drives/Machine learning based/LBW/Second Roudn Revisions/Analysis/Revision Submit/Figures"

if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# --- 3. Check input files ---
stopifnot(file.exists(file_bd), file.exists(file_np))

# --- 4. Read TIFF figures ---
img_bd <- image_read(file_bd)
img_np <- image_read(file_np)

# --- 5. Resize both figures to equal width ---
target_width <- 1800

img_bd <- image_resize(img_bd, paste0(target_width, "x"))
img_np <- image_resize(img_np, paste0(target_width, "x"))

# --- 6. Add panel labels ---
img_bd <- image_annotate(
  img_bd, "A",
  gravity = "northwest",
  location = "+35+25",
  size = 65,
  weight = 700,
  color = "black"
)

img_np <- image_annotate(
  img_np, "B",
  gravity = "northwest",
  location = "+35+25",
  size = 65,
  weight = 700,
  color = "black"
)

# --- 7. Combine horizontally (A | B) ---
combined_figure <- image_append(
  c(img_bd, img_np),
  stack = FALSE
)

# --- 8. Save final TIFF (600 DPI, LZW compression) ---
output_file <- file.path(
  output_dir,
  "Figure_5_Boruta_Feature_Selection_Bangladesh_Nepal.tiff"
)

image_write(
  combined_figure,
  path = output_file,
  format = "tiff",
  compression = "lzw",
  density = "600x600"
)

# --- 9. Confirm output ---
cat("Combined Figure 5 saved successfully!\n")
cat("Output:", output_file, "\n")
print(image_info(combined_figure))














library(magick)

# --- 1. Input files ---
file_bd <- "E:/f drives/Machine learning based/LBW/Row Data and Codes/R studio Codes/Outputs_BD/Figures_BD/Figure_S1_LovePlot_PrePost_IPW_Bangladesh.tiff"

file_np <- "E:/f drives/Machine learning based/LBW/Row Data and Codes/R studio Codes/Outputs/Nepal_Figures/Figure_S1_LovePlot_PrePost_IPW_Nepal.tiff"

# --- 2. Output directory ---
output_dir <- "E:/f drives/Machine learning based/LBW/Second Roudn Revisions/Analysis/Revision Submit/Figures"

if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# --- 3. Check input files ---
stopifnot(file.exists(file_bd), file.exists(file_np))

# --- 4. Read TIFF figures ---
img_bd <- image_read(file_bd)
img_np <- image_read(file_np)

# --- 5. Resize both figures to equal width ---
target_width <- 1800

img_bd <- image_resize(img_bd, paste0(target_width, "x"))
img_np <- image_resize(img_np, paste0(target_width, "x"))

# --- 6. Add panel labels ---
img_bd <- image_annotate(
  img_bd, "A",
  gravity = "northwest",
  location = "+35+25",
  size = 65,
  weight = 700,
  color = "black"
)

img_np <- image_annotate(
  img_np, "B",
  gravity = "northwest",
  location = "+35+25",
  size = 65,
  weight = 700,
  color = "black"
)

# --- 7. Combine horizontally (A | B) ---
combined_figure <- image_append(
  c(img_bd, img_np),
  stack = FALSE
)

# --- 8. Save final TIFF (600 DPI, LZW compression) ---
output_file <- file.path(
  output_dir,
  "Figure_S1_LovePlot_PrePost_IPW_Bangladesh_Nepal.tiff"
)

image_write(
  combined_figure,
  path = output_file,
  format = "tiff",
  compression = "lzw",
  density = "600x600"
)

# --- 9. Confirm output ---
cat("Combined Figure S1 saved successfully!\n")
cat("Output:", output_file, "\n")
print(image_info(combined_figure))










library(magick)

# --- 1. Input files ---
file_bd <- "E:/f drives/Machine learning based/LBW/Row Data and Codes/R studio Codes/Outputs_BD/Figures_BD/Figure_S2_LovePlot_Pre_IPW_Bangladesh.tiff"

file_np <- "E:/f drives/Machine learning based/LBW/Row Data and Codes/R studio Codes/Outputs/Nepal_Figures/Figure_S2_LovePlot_Pre_IPW_Nepal.tiff"

# --- 2. Output directory ---
output_dir <- "E:/f drives/Machine learning based/LBW/Second Roudn Revisions/Analysis/Revision Submit/Figures"

if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# --- 3. Check input files ---
stopifnot(file.exists(file_bd), file.exists(file_np))

# --- 4. Read TIFF figures ---
img_bd <- image_read(file_bd)
img_np <- image_read(file_np)

# --- 5. Resize both figures to equal width ---
target_width <- 1800

img_bd <- image_resize(img_bd, paste0(target_width, "x"))
img_np <- image_resize(img_np, paste0(target_width, "x"))

# --- 6. Add panel labels ---
img_bd <- image_annotate(
  img_bd, "A",
  gravity = "northwest",
  location = "+35+25",
  size = 65,
  weight = 700,
  color = "black"
)

img_np <- image_annotate(
  img_np, "B",
  gravity = "northwest",
  location = "+35+25",
  size = 65,
  weight = 700,
  color = "black"
)

# --- 7. Combine horizontally (A | B) ---
combined_figure <- image_append(
  c(img_bd, img_np),
  stack = FALSE
)

# --- 8. Save final TIFF (600 DPI, LZW compression) ---
output_file <- file.path(
  output_dir,
  "Figure_S2_LovePlot_Pre_IPW_Bangladesh_Nepal.tiff"
)

image_write(
  combined_figure,
  path = output_file,
  format = "tiff",
  compression = "lzw",
  density = "600x600"
)

# --- 9. Confirm output ---
cat("Combined Figure S2 saved successfully!\n")
cat("Output:", output_file, "\n")
print(image_info(combined_figure))








library(magick)

# --- 1. Input files ---
file_bd <- "E:/f drives/Machine learning based/LBW/Row Data and Codes/R studio Codes/Outputs_BD/Figures_BD/Figure_S3_IPW_Distribution_Bangladesh.tiff"

file_np <- "E:/f drives/Machine learning based/LBW/Row Data and Codes/R studio Codes/Outputs/Nepal_Figures/Figure_S3_IPW_Distribution_Nepal.tiff"

# --- 2. Output directory ---
output_dir <- "E:/f drives/Machine learning based/LBW/Second Roudn Revisions/Analysis/Revision Submit/Figures"

if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# --- 3. Check input files ---
stopifnot(file.exists(file_bd), file.exists(file_np))

# --- 4. Read TIFF figures ---
img_bd <- image_read(file_bd)
img_np <- image_read(file_np)

# --- 5. Resize both figures to equal width ---
target_width <- 1800

img_bd <- image_resize(img_bd, paste0(target_width, "x"))
img_np <- image_resize(img_np, paste0(target_width, "x"))

# --- 6. Add panel labels ---
img_bd <- image_annotate(
  img_bd, "A",
  gravity = "northwest",
  location = "+35+25",
  size = 65,
  weight = 700,
  color = "black"
)

img_np <- image_annotate(
  img_np, "B",
  gravity = "northwest",
  location = "+35+25",
  size = 65,
  weight = 700,
  color = "black"
)

# --- 7. Combine horizontally (A | B) ---
combined_figure <- image_append(
  c(img_bd, img_np),
  stack = FALSE
)

# --- 8. Save final TIFF (600 DPI, LZW compression) ---
output_file <- file.path(
  output_dir,
  "Figure_S3_IPW_Distribution_Bangladesh_Nepal.tiff"
)

image_write(
  combined_figure,
  path = output_file,
  format = "tiff",
  compression = "lzw",
  density = "600x600"
)

# --- 9. Confirm output ---
cat("Combined Figure S3 saved successfully!\n")
cat("Output:", output_file, "\n")
print(image_info(combined_figure))












library(magick)

# --- 1. Input files ---
file_bd <- "E:/f drives/Machine learning based/LBW/Row Data and Codes/R studio Codes/Outputs_BD/Figures_BD/Figure_S4_IPW_Truncated_1pct_Bangladesh.tiff"

file_np <- "E:/f drives/Machine learning based/LBW/Row Data and Codes/R studio Codes/Outputs/Nepal_Figures/Figure_S4_IPW_Truncated_1pct_Nepal.tiff"

# --- 2. Output directory ---
output_dir <- "E:/f drives/Machine learning based/LBW/Second Roudn Revisions/Analysis/Revision Submit/Figures"

if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# --- 3. Check input files ---
stopifnot(file.exists(file_bd), file.exists(file_np))

# --- 4. Read TIFF figures ---
img_bd <- image_read(file_bd)
img_np <- image_read(file_np)

# --- 5. Resize both figures to equal width ---
target_width <- 1800

img_bd <- image_resize(img_bd, paste0(target_width, "x"))
img_np <- image_resize(img_np, paste0(target_width, "x"))

# --- 6. Add panel labels ---
img_bd <- image_annotate(
  img_bd, "A",
  gravity = "northwest",
  location = "+35+25",
  size = 65,
  weight = 700,
  color = "black"
)

img_np <- image_annotate(
  img_np, "B",
  gravity = "northwest",
  location = "+35+25",
  size = 65,
  weight = 700,
  color = "black"
)

# --- 7. Combine horizontally (A | B) ---
combined_figure <- image_append(
  c(img_bd, img_np),
  stack = FALSE
)

# --- 8. Save final TIFF (600 DPI, LZW compression) ---
output_file <- file.path(
  output_dir,
  "Figure_S4_IPW_Truncated_1pct_Bangladesh_Nepal.tiff"
)

image_write(
  combined_figure,
  path = output_file,
  format = "tiff",
  compression = "lzw",
  density = "600x600"
)

# --- 9. Confirm output ---
cat("Combined Figure S4 saved successfully!\n")
cat("Output:", output_file, "\n")
print(image_info(combined_figure))



