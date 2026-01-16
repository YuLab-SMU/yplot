# yplot 0.1.0

## Build Pipeline

*   Added `y_build()` to compile `yplot` specs into a backend-ready `yplot_built` structure.
*   Standardized mapping merge rules (global mapping overridden by layer mapping).
*   Refactored base/grid/d3 backends to render from `yplot_built` for cross-backend consistency.
*   Added testthat coverage for build and save workflows.

# yplot 0.0.1

## Core Features

*   **Architecture**: Implemented a "Grammar of Graphics Compiler" architecture that decouples the plot specification (The Why) from the rendering implementation (The How).
*   **Intermediate Representation (IR)**: Defined the `yplot` S3 object structure as a backend-agnostic IR containing data, mappings, layers, and scales.
*   **Pipe-based API**: Introduced a modern, pipe-friendly API (`|>`) using `y_` prefixed functions (`yplot()`, `y_aes()`, `y_point()`, `y_line()`) to avoid conflicts with `ggplot2` and `+` operator.

## Backends

*   **Backend System**: Implemented a dynamic backend dispatch system. Users can set the backend globally via `yplot_backend("name")` or per-plot via `p |> yplot_backend("name")`.
*   **Base Graphics**: Full support for rendering scatter plots and line charts using R's native `graphics` package.
*   **Grid Graphics**: Support for rendering using the `grid` package (similar to ggplot2's engine).
*   **D3.js (Web)**: Experimental support for rendering to interactive HTML/SVG using D3.js. Automatically generates an HTML file and opens it in the default browser.

## User Interface

*   **Global Configuration**: `yplot_backend()` allows "set once, run everywhere" configuration.
*   **Smart Defaults**: `yplot()` defaults to `NULL` backend, dynamically resolving to the global setting at print time.
*   **S3 Methods**: Registered `print.yplot` method to ensure seamless rendering in interactive sessions and proper handling of return values (`invisible(NULL)`).

## Bug Fixes

*   Fixed an issue where `print(p)` would output the raw object structure to the console instead of rendering the plot in some environments.
*   Fixed rendering issues in non-interactive environments by forcing device activation (`dev.new()`) for the base backend.
*   Corrected S3 method registration in `NAMESPACE` to ensure `print()` dispatch works correctly.
