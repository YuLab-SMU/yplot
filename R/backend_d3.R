#' Render plot using D3 (HTML)
#'
#' @param plot A yplot_built object
#' @param file Output HTML file path. If NULL, uses a temporary file.
#' @param open Whether to open the HTML file in a browser.
#' @param ... Additional arguments
#' @export
render_d3 <- function(plot, file = NULL, open = TRUE, ...) {
  message("Rendering to D3... (HTML)")

  if (inherits(plot, "yplot")) {
    plot <- y_build(plot)
  }
  if (!inherits(plot, "yplot_built")) {
    stop("plot must be a yplot_built object")
  }
  
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Package 'jsonlite' is required for D3 backend")
  }

  labels <- plot$labels
  xlab <- if (is.null(labels[["x"]])) "" else labels[["x"]]
  ylab <- if (is.null(labels[["y"]])) "" else labels[["y"]]

  spec <- list(
    ranges = plot$ranges,
    labels = list(x = xlab, y = ylab),
    layers = lapply(plot$layers, function(l) {
      list(
        geom = l$geom,
        params = l$params,
        data = l$data
      )
    })
  )

  json_spec <- jsonlite::toJSON(spec, auto_unbox = TRUE, dataframe = "rows")
  
  # HTML Template
  html_content <- sprintf('
<!DOCTYPE html>
<html lang="en">
<head>
    <meta charset="UTF-8">
    <title>yplot D3</title>
    <script src="https://d3js.org/d3.v7.min.js"></script>
    <style>
        body { font-family: sans-serif; margin: 20px; }
        .axis path, .axis line { fill: none; stroke: #000; shape-rendering: crispEdges; }
        .dot { stroke: #000; }
        .line { fill: none; stroke-width: 2px; }
    </style>
</head>
<body>
    <h2>yplot D3 Output</h2>
    <div id="chart"></div>
    <script>
        const spec = %s;
        const ranges = spec.ranges;
        const layers = spec.layers;
        const xLabel = spec.labels.x;
        const yLabel = spec.labels.y;

        const margin = {top: 20, right: 20, bottom: 30, left: 40},
              width = 600 - margin.left - margin.right,
              height = 400 - margin.top - margin.bottom;

        const svg = d3.select("#chart").append("svg")
            .attr("width", width + margin.left + margin.right)
            .attr("height", height + margin.top + margin.bottom)
          .append("g")
            .attr("transform", "translate(" + margin.left + "," + margin.top + ")");

        // Scales
        const x = d3.scaleLinear()
            .range([0, width])
            .domain(ranges.x).nice();

        const y = d3.scaleLinear()
            .range([height, 0])
            .domain(ranges.y).nice();

        // Axes
        svg.append("g")
            .attr("class", "x axis")
            .attr("transform", "translate(0," + height + ")")
            .call(d3.axisBottom(x));

        svg.append("g")
            .attr("class", "y axis")
            .call(d3.axisLeft(y));
            
        // Labels
        svg.append("text")
            .attr("transform", "translate(" + (width/2) + " ," + (height + margin.top + 10) + ")")
            .style("text-anchor", "middle")
            .text(xLabel);
            
        svg.append("text")
            .attr("transform", "rotate(-90)")
            .attr("y", 0 - margin.left)
            .attr("x",0 - (height / 2))
            .attr("dy", "1em")
            .style("text-anchor", "middle")
            .text(yLabel);

        for (const layer of layers) {
            const geom = layer.geom;
            const params = layer.params || {};
            const data = (layer.data || []).slice().filter(d => Number.isFinite(d.x) && Number.isFinite(d.y));
            const col = params.color || (geom === "line" ? "#1f77b4" : "steelblue");
            const size = params.size || (geom === "line" ? 2 : 3.5);

            if (geom === "point") {
                svg.append("g")
                    .selectAll("circle")
                    .data(data)
                  .enter().append("circle")
                    .attr("r", size)
                    .attr("cx", d => x(d.x))
                    .attr("cy", d => y(d.y))
                    .style("fill", col)
                    .style("opacity", 0.7);
            }

            if (geom === "line") {
                data.sort((a, b) => a.x - b.x);
                const line = d3.line()
                    .x(d => x(d.x))
                    .y(d => y(d.y));

                svg.append("path")
                    .datum(data)
                    .attr("fill", "none")
                    .attr("stroke", col)
                    .attr("stroke-width", size)
                    .attr("d", line);
            }
        }
    </script>
</body>
</html>
', json_spec)

  out_file <- file
  if (is.null(out_file) || is.na(out_file) || !nzchar(out_file)) {
    out_file <- tempfile(fileext = ".html")
  }
  writeLines(html_content, out_file)
  
  message("HTML generated at: ", out_file)
  if (isTRUE(open)) {
    utils::browseURL(normalizePath(out_file, winslash = "/", mustWork = FALSE))
  }
  
  out_file
}
