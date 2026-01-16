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
    guides = plot$guides,
    theme = plot$theme,
    coord = plot$coord,
    facet = plot$facet
  )
  if (!is.null(plot$panels)) {
    spec$panels <- lapply(plot$panels, function(p) {
      list(
        value = p$value,
        layers = lapply(p$layers, function(l) {
          list(geom = l$geom, params = l$params, data = l$data)
        })
      )
    })
  } else {
    spec$layers <- lapply(plot$layers, function(l) {
      list(
        geom = l$geom,
        params = l$params,
        data = l$data
      )
    })
  }

  json_spec <- jsonlite::toJSON(spec, auto_unbox = TRUE, dataframe = "rows")
  
  clip <- TRUE
  if (!is.null(plot$coord) && !is.null(plot$coord$clip)) {
    clip <- isTRUE(plot$coord$clip)
  }

  clip_js <- "const layerGroup = svg.append(\"g\");"
  if (isTRUE(clip)) {
    clip_js <- paste0(
      "const clipId = \"clip-\" + idx;\n",
      "svgRoot.append(\"defs\").append(\"clipPath\")\n",
      "    .attr(\"id\", clipId)\n",
      "  .append(\"rect\")\n",
      "    .attr(\"x\", 0)\n",
      "    .attr(\"y\", 0)\n",
      "    .attr(\"width\", width)\n",
      "    .attr(\"height\", height);\n\n",
      "const layerGroup = svg.append(\"g\").attr(\"clip-path\", \"url(#\" + clipId + \")\");"
    )
  }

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
    <div id="legend"></div>
    <div id="chart"></div>
    <script>
        const spec = %s;
        const ranges = spec.ranges;
        const layers = spec.layers;
        const panels = spec.panels;
        const guides = spec.guides || {};
        const xLabel = spec.labels.x;
        const yLabel = spec.labels.y;
        const theme = spec.theme || {};
        const facet = spec.facet || null;

        const margin = {top: 20, right: 20, bottom: 30, left: 40},
              width = 600 - margin.left - margin.right,
              height = 400 - margin.top - margin.bottom;

        function drawOne(container, layerList, titleText, idx) {
            const wrapper = d3.select(container).append("div").style("margin", "14px 0");
            if (titleText) {
                wrapper.append("div").style("font-weight", "600").style("margin", "0 0 6px 0").text(titleText);
            }

            const svgRoot = wrapper.append("svg")
                .attr("width", width + margin.left + margin.right)
                .attr("height", height + margin.top + margin.bottom);

            const panelBg = theme.panel_background || "white";
            const panelBorder = theme.panel_border || "#999";
            svgRoot.append("rect")
                .attr("x", margin.left)
                .attr("y", margin.top)
                .attr("width", width)
                .attr("height", height)
                .attr("fill", panelBg)
                .attr("stroke", panelBorder);

            const svg = svgRoot.append("g")
                .attr("transform", "translate(" + margin.left + "," + margin.top + ")");

            const x = d3.scaleLinear()
                .range([0, width])
                .domain(ranges.x).nice();

            const y = d3.scaleLinear()
                .range([height, 0])
                .domain(ranges.y).nice();

            svg.append("g")
                .attr("class", "x axis")
                .attr("transform", "translate(0," + height + ")")
                .call(d3.axisBottom(x));

            svg.append("g")
                .attr("class", "y axis")
                .call(d3.axisLeft(y));

            svg.append("text")
                .attr("transform", "translate(" + (width/2) + " ," + (height + margin.top + 10) + ")")
                .style("text-anchor", "middle")
                .text(xLabel);

            svg.append("text")
                .attr("transform", "rotate(-90)")
                .attr("y", 0 - margin.left)
                .attr("x", 0 - (height / 2))
                .attr("dy", "1em")
                .style("text-anchor", "middle")
                .text(yLabel);

            %s

            for (const layer of layerList) {
                const geom = layer.geom;
                const params = layer.params || {};
                const data = (layer.data || []).slice().filter(d => Number.isFinite(d.x) && Number.isFinite(d.y));
                const col = params.color || (geom === "line" ? "#1f77b4" : "steelblue");
                const fill = params.fill || col;
                const size = params.size || (geom === "line" ? 2 : 3.5);
                const alpha = params.alpha || 0.7;

                if (geom === "point") {
                    layerGroup.append("g")
                        .selectAll("circle")
                        .data(data)
                      .enter().append("circle")
                        .attr("r", d => (Number.isFinite(d.size) ? d.size * 3.5 : size))
                        .attr("cx", d => x(d.x))
                        .attr("cy", d => y(d.y))
                        .style("fill", d => d.colour || col)
                        .style("opacity", d => (Number.isFinite(d.alpha) ? d.alpha : alpha));
                }

                if (geom === "line") {
                    data.sort((a, b) => a.x - b.x);
                    const line = d3.line()
                        .x(d => x(d.x))
                        .y(d => y(d.y));

                    const lineCol = (data.find(d => d.colour)?.colour) || col;
                    const lineAlpha = (data.find(d => Number.isFinite(d.alpha))?.alpha) || alpha;
                    const lineSize = (data.find(d => Number.isFinite(d.size))?.size) || size;

                    layerGroup.append("path")
                        .datum(data)
                        .attr("fill", "none")
                        .attr("stroke", lineCol)
                        .attr("stroke-width", lineSize)
                        .attr("opacity", lineAlpha)
                        .attr("d", line);
                }

                if (geom === "bar") {
                    const barData = (layer.data || []).slice().filter(d => Number.isFinite(d.xmin) && Number.isFinite(d.xmax) && Number.isFinite(d.ymin) && Number.isFinite(d.ymax));
                    const border = params.border || null;
                    layerGroup.append("g")
                        .selectAll("rect")
                        .data(barData)
                      .enter().append("rect")
                        .attr("x", d => x(d.xmin))
                        .attr("width", d => Math.max(0, x(d.xmax) - x(d.xmin)))
                        .attr("y", d => y(d.ymax))
                        .attr("height", d => Math.max(0, y(d.ymin) - y(d.ymax)))
                        .attr("fill", d => d.colour || fill)
                        .attr("opacity", d => (Number.isFinite(d.alpha) ? d.alpha : alpha))
                        .attr("stroke", border)
                        .attr("stroke-width", d => (border ? (Number.isFinite(d.size) ? d.size : size) : 0));
                }
            }
        }

        if (guides.colour && Array.isArray(guides.colour.keys) && Array.isArray(guides.colour.values)) {
            const title = guides.colour.title || "colour";
            const legend = d3.select("#legend");
            legend.append("div").style("font-weight", "600").style("margin-bottom", "6px").text(title);
            const items = legend.append("div");
            for (let i = 0; i < guides.colour.keys.length; i++) {
                const row = items.append("div").style("display", "flex").style("align-items", "center").style("gap", "8px").style("margin", "2px 0");
                row.append("div")
                    .style("width", "10px")
                    .style("height", "10px")
                    .style("background", guides.colour.values[i])
                    .style("border", "1px solid #444");
                row.append("div").text(guides.colour.keys[i]);
            }
        }

        if (Array.isArray(panels) && panels.length > 0) {
            for (let i = 0; i < panels.length; i++) {
                const p = panels[i];
                let titleText = null;
                if (facet && facet.var && p.value) {
                    titleText = facet.var + " = " + p.value;
                }
                drawOne("#chart", p.layers || [], titleText, i + 1);
            }
        } else {
            drawOne("#chart", layers || [], null, 1);
        }
    </script>
</body>
</html>
', json_spec, clip_js)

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
