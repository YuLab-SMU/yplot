# Simulate package loading
files <- list.files("R", full.names = TRUE)
for (f in files) source(f)

# Create a plot using the Pipe syntax
message("Creating plot object using Pipe |> ...")
p <- yplot(mtcars, y_aes(x = wt, y = mpg)) |>
     y_point(color = "red") |>
     y_line(color = "blue")

# Render with Base
message("\n--- Rendering with Base Graphics ---")
print(p, backend = "base")

# Render with Grid
message("\n--- Rendering with Grid Graphics ---")
print(p, backend = "grid")

# Render with D3
message("\n--- Rendering with D3 (JSON Spec) ---")
# Mock jsonlite if not available
if (!requireNamespace("jsonlite", quietly = TRUE)) {
    jsonlite <- list(toJSON = function(...) print("JSON output placeholder"))
}
print(p, backend = "d3")
