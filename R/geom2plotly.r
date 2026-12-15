#' @name plotly_helpers
#' @title Plotly helpers
#' @export
#' @importFrom plotly to_basic
#' @description Helper functions to make it easier to automatically create plotly charts
#' @export
#' @examples
#' # example code
#' library(plotly)
#' data(flea, package = "GGally")
#' flea_pcp <- flea %>%
#'   pcp_select(species, 2:7, species) %>%
#'   pcp_scale(method="uniminmax") %>%
#'   pcp_arrange()
#' flea_plotly <- highlight_key(flea_pcp, ~pcp_id)
#' p <- flea_plotly  |>
#'   ggplot(aes_pcp()) +
#'   geom_pcp_axes() +
#'   geom_pcp(aes(colour = species, label = pcp_id))
#
#' pp <- ggplotly(p, tooltip = "hovertext")
#' pp |> pcp_hover()
#'
pcp_hover <- function(pp, color = NULL,
                      opacity_dim = getOption("opacityDim", 0.2), tol = 3) {
  pp |>
    plotly::layout(hovermode = "closest") |>
    plotly::highlight(on = "plotly_selected",
                      off = "plotly_deselect") |>   # move the built-in highlight off hover/click
    htmlwidgets::onRender("
function(el, x, opts) {
  var overlay = [], dimmed = null, timer = null;

  function keyedLines() {                  // indices of traces drawn by geom_pcp
    var idx = [];
    el._fullData.forEach(function(fd, i) {
      if (el.data[i].key && fd.mode === 'lines') idx.push(i);
    });
    return idx;
  }
  function removeOverlay() {
    if (overlay.length) { Plotly.deleteTraces(el, overlay); overlay = []; }
  }
  function dim() {
    if (dimmed) return;
    var idx = keyedLines();
    dimmed = { idx: idx,
               opacity: idx.map(function(i) { return el._fullData[i].opacity; }) };
    Plotly.restyle(el, { opacity: opts.opacityDim }, idx);
  }
  function undim() {
    if (!dimmed) return;
    Plotly.restyle(el, { opacity: dimmed.opacity }, dimmed.idx);
    dimmed = null;
  }

  el.on('plotly_hover', function(ev) {
    clearTimeout(timer);
    var pt = ev.points[0];
    if (!el.data[pt.curveNumber].key) return;      // hovered something other than a pcp line
    var xa = pt.xaxis, ya = pt.yaxis;
    var px = xa.d2p(pt.x), py = ya.d2p(pt.y);

    // 1. keys of all vertices within tol pixels, same panel only
    var hits = {};
    keyedLines().forEach(function(ti) {
      var tr = el.data[ti], fd = el._fullData[ti];
      if (fd.xaxis !== xa._id || fd.yaxis !== ya._id) return;
      for (var i = 0; i < tr.x.length; i++) {
        if (tr.x[i] === null) continue;
        if (Math.abs(xa.d2p(tr.x[i]) - px) <= opts.tol &&
            Math.abs(ya.d2p(tr.y[i]) - py) <= opts.tol) hits[tr.key[i]] = ti;
      }
    });

    // 2. one overlay per hit key, in the original (or highlight) colour
    removeOverlay();
    dim();
    var traces = Object.keys(hits).map(function(k) {
      var ti = hits[k], tr = el.data[ti], xs = [], ys = [];
      for (var i = 0; i < tr.x.length; i++)
        if (tr.key[i] == k) { xs.push(tr.x[i]); ys.push(tr.y[i]); }
      return { x: xs, y: ys, mode: 'lines',
               xaxis: tr.xaxis, yaxis: tr.yaxis,
               opacity: dimmed.opacity[dimmed.idx.indexOf(ti)],
               line: { color: opts.color || tr.line.color, width: tr.line.width },
               hoverinfo: 'skip', showlegend: false };
    });
    var n = el.data.length;
    Plotly.addTraces(el, traces);
    overlay = traces.map(function(_, j) { return n + j; });
  });

  el.on('plotly_unhover', function() {
    timer = setTimeout(function() { removeOverlay(); undim(); }, 50);
  });
}", data = list(color = color, opacityDim = opacity_dim, tol = tol))
}


#' @rdname plotly_helpers
#' @export
to_basic.GeomPcp <- function(data, prestats_data, layout, params, p, ...) {
   data$hovertext <- paste0(as.character(data$x_plotlyDomain), ": ", data$value)

   data <- data[order(data[["x"]]), ]
   prefix_class(data, "GeomPath")
}



#' @rdname plotly_helpers
#' @export
to_basic.GeomPcp_axes <- function(data, prestats_data, layout, params, p, ...) {
  prefix_class(data, "GeomBlank") # no text for the axes
}

#' @rdname plotly_helpers
#' @export
to_basic.GeomPcp_labels <- function(data, prestats_data, layout, params, p, ...) {
  prefix_class(data, "GeomBlank") # no text for the axes
}

#' @rdname plotly_helpers
#' @export
to_basic.GeomPcp_boxes <- function(data, prestats_data, layout, params, p, ...) {
  prefix_class(data, "GeomBlank") # no text for the axes
}


#' @rdname plotly_helpers
#' @keywords internal
prefix_class <- function(x, y) {
  structure(x, class = unique(c(y, class(x))))
}


#' @rdname plotly_helpers
#' @export
to_basic.GeomPcp <- function(data, prestats_data, layout, params, p, ...) {
  aw <- params$axiswidth %||% c(0, 0.1)
  w  <- ifelse(data$class == "factor", aw[2], aw[1])
  left  <- transform(data, x = x - w)              # y   = entry height
  right <- transform(data, x = x + w, y = yend)    # yend = exit height
  data <- rbind(left, right)
  data <- data[order(data$group, data$x), ]
  data$hovertext <- paste0(data$x_plotlyDomain, ": ", data$value)
  prefix_class(data, "GeomPath")
}


