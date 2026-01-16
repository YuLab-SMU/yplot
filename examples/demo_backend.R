# Simulate package loading
files <- list.files("R", full.names = TRUE)
for (f in files) source(f)

message("\n=== 1. Default Behavior (should be Base) ===")
# Default backend is base
p <- yplot(mtcars, y_aes(x = wt, y = mpg)) |>
     y_point(color = "red")

print(p)

message("\n=== 2. Using Pipe to set Backend (Grid) ===")
# Set backend via pipe
p |> yplot_backend("grid") |> print()

message("\n=== 3. Using Global Setting (D3) ===")
# Set global backend
yplot_backend("d3")

# Create new plot (should inherit global setting)
p2 <- yplot(mtcars, y_aes(x = cyl, y = mpg)) |>
      y_point(color = "blue")

# Mock jsonlite if needed
if (!requireNamespace("jsonlite", quietly = TRUE)) {
    jsonlite <- list(toJSON = function(...) print("JSON output placeholder"))
}

print(p2)

message("\n=== 4. Resetting Global to Base ===")
yplot_backend("base")
