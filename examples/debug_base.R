# Test Base Backend specifically
files <- list.files("R", full.names = TRUE)
for (f in files) source(f)

# Set global backend
yplot_backend("base")

# Output to PNG to verify rendering works
png_file <- "test_base.png"
png(png_file, width = 800, height = 600)

message("Generating plot to ", png_file, "...")

tryCatch({
  p <- yplot(mtcars, y_aes(x = wt, y = mpg)) |> 
       y_point(color = "red", size = 2) |>
       y_line(color = "blue")
  
  # Explicitly print to trigger rendering on the png device
  print(p)
  
  message("Plot command executed.")
}, error = function(e) {
  message("Error during plotting: ", e$message)
})

dev.off()

if (file.exists(png_file)) {
  message("Success: PNG file created. Size: ", file.size(png_file), " bytes.")
} else {
  message("Failure: PNG file was not created.")
}
