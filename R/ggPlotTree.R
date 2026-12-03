# install.packages(c("ggplot2", "ggfittext"))

.ggplotSemtree <- function(
    tree,
    digits = 2,
    parameters = NULL,
    get_estimates = NULL,
    leaf_plot = NULL,
    leaf_plot_width = 4,
    leaf_plot_height = 3,
    leaf_plot_padding = 0.05,
    text_size = 3.5,
    node_width = 2.4,
    horizontal_gap = 0.6,
    branch_space = 1.5,
    wrap_width = 30,
    badge_radius = 0.22,
    rule_describes = c("right", "left"),
    inner_fill = "#E8F0FA",
    leaf_fill = "white"
#    leaf_fill = "#F0F7ED"
) {
  if (!requireNamespace("ggplot2", quietly = TRUE) ||
      !requireNamespace("ggfittext", quietly = TRUE)) {
    stop("Please install ggplot2 and ggfittext.")
  }
  
  rule_describes <- match.arg(rule_describes)
  
  stopifnot(
    text_size > 0,
    node_width > 0,
    horizontal_gap > 0,
   # branch_space > 0,
    wrap_width >= 1,
    badge_radius > 0,
    leaf_plot_width > 0,
    leaf_plot_height > 0,
    leaf_plot_padding >= 0
  )
  
  if (!is.null(leaf_plot) && !is.function(leaf_plot)) {
    stop("leaf_plot must be NULL or a function taking a leaf node.")
  }
  
  # Define the extractor here to avoid circular default arguments.
  if (is.null(get_estimates)) {
    get_estimates <- function(node) {
      model <- node$model
      
      if (is.null(model)) {
        stop("A leaf node has no fitted model in node$model.")
      }
      
      if (inherits(model, "MxModel")) {
        return(OpenMx::omxGetParameters(model))
      }
      
      if (inherits(model, "lavaan")) {
        return(lavaan::coef(model))
      }
      
      stats::coef(model)
    }
  }
  
  if (!is.function(get_estimates)) {
    stop("get_estimates must be NULL or a function.")
  }
  
  # Layout coordinates are approximately centimetres.
  points_per_mm <- 72.27 / 25.4
  line_height <- text_size / 10 + 0.15
  char_width <- text_size / 10 * 0.55
  sample_gap <- 0.15
  sample_height <- line_height + sample_gap
  
  wrap_label <- function(x) {
    paste(
      strwrap(as.character(x), width = wrap_width),
      collapse = "\n"
    )
  }
  
  format_values <- function(x) {
    if (is.numeric(x)) {
      format(signif(x, digits), trim = TRUE)
    } else {
      as.character(x)
    }
  }
  
  rule_labels <- function(rule) {
    value <- rule$value
    relation <- rule$relation
    
    if (is.null(relation) ||
        length(relation) != 1L ||
        is.null(value)) {
      stop(
        "Each internal node needs rule$relation and rule$value."
      )
    }
    
    relation <- as.character(relation)
    
    if (relation %in% c("%in%", "in")) {
      values <- paste(format_values(value), collapse = ", ")
      
      yes <- wrap_label(paste0("in {", values, "}"))
      no <- wrap_label(paste0("not in {", values, "}"))
    } else {
      opposite <- c(
        ">" = "<=",
        ">=" = "<",
        "<" = ">=",
        "<=" = ">",
        "==" = "!=",
        "!=" = "=="
      )
      
      if (!relation %in% names(opposite) ||
          length(value) != 1L) {
        stop(
          "Unsupported split rule: ", relation,
          ". Customize rule_labels() for this rule."
        )
      }
      
      value <- format_values(value)
      yes <- wrap_label(paste(relation, value))
      no <- wrap_label(paste(opposite[[relation]], value))
    }
    
    if (rule_describes == "right") {
      c(left = no, right = yes)
    } else {
      c(left = yes, right = no)
    }
  }
  
  leaf_label <- function(node) {
    estimates <- get_estimates(node)
    
    if (!is.numeric(estimates) || !is.null(dim(estimates))) {
      stop(
        "get_estimates() must return a numeric vector, ",
        "preferably with parameter names."
      )
    }
    
    if (is.null(names(estimates))) {
      names(estimates) <- paste0(
        "parameter ", seq_along(estimates)
      )
    }
    
    if (!is.null(parameters)) {
      missing_parameters <- setdiff(
        parameters, names(estimates)
      )
      
      if (length(missing_parameters)) {
        stop(
          "Unknown leaf parameters: ",
          paste(missing_parameters, collapse = ", ")
        )
      }
      
      estimates <- estimates[parameters]
    }
    
    if (!length(estimates)) {
      return("Leaf")
    }
    
    labels <- paste0(
      names(estimates),
      " = ",
      formatC(estimates, format = "f", digits = digits)
    )
    
    paste(
      vapply(labels, wrap_label, character(1)),
      collapse = "\n"
    )
  }
  
  #all_params <- sapply(getLeafs(tree),function(x){x$params})
  #min_x <- min(all_params, na.rm=TRUE)
  #max_x <- max(all_params, na.rm=TRUE)
  
  
  # ------------------------------------------------------------
  # Pass 1: measure nodes and subtree footprints.
  # ------------------------------------------------------------
  
  measure <- function(node, depth = 0L) {
    has_left <- !is.null(node$left_child)
    has_right <- !is.null(node$right_child)
    
    if (xor(has_left, has_right)) {
      stop("Each internal node must have two children.")
    }
    
    leaf <- !has_left
    sample_size <- node$N
    
    if (is.null(sample_size)) {
      sample_size <- NA_real_
    }
    
    if (!is.numeric(sample_size) ||
        length(sample_size) != 1L) {
      stop("node$N must be a single numeric value.")
    }
    
    if (!is.na(sample_size) &&
        (!is.finite(sample_size) || sample_size < 0)) {
      stop("node$N must be nonnegative and finite.")
    }
    
    leaf_grob <- NULL
    
    if (leaf) {
      children <- NULL
      branch_labels <- NULL
      
      if (is.null(leaf_plot)) {
        label <- leaf_label(node)
      } else {
        # The callback receives the original leaf node.
        figure <- leaf_plot(node)
        
        if (!inherits(figure, "ggplot")) {
          stop("leaf_plot(node) must return a ggplot object.")
        }
        
        leaf_grob <- ggplot2::ggplotGrob(figure)
        label <- ""
      }
    } else {
      variable <- node$rule$name
      
      if (is.null(variable) || length(variable) != 1L) {
        stop("Each internal node needs rule$name.")
      }
      
      label <- wrap_label(variable)
      branch_labels <- rule_labels(node$rule)
      
      children <- list(
        measure(node$left_child, depth + 1L),
        measure(node$right_child, depth + 1L)
      )
    }
    
    if (!is.null(leaf_grob)) {
      width <- max(
        node_width,
        leaf_plot_width + 2 * leaf_plot_padding,
        2 * badge_radius + 0.4
      )
      
      height <- leaf_plot_height +
        2 * leaf_plot_padding + badge_radius
    } else {
      lines <- strsplit(label, "\n", fixed = TRUE)[[1]]
      
      width <- max(
        node_width,
        max(c(0, nchar(lines))) * char_width + 0.5,
        2 * badge_radius + 0.4
      )
      
      height <- max(1L, length(lines)) * line_height +
        0.45 + badge_radius
    }
    
    subtree_width <- width
    
    if (!leaf) {
      for (i in seq_along(children)) {
        edge_lines <- strsplit(
          branch_labels[i], "\n", fixed = TRUE
        )[[1]]
        
        children[[i]]$subtree_width <- max(
          children[[i]]$subtree_width,
          max(c(0, nchar(edge_lines))) * char_width + 0.5
        )
      }
      
      children_width <- sum(vapply(
        children,
        function(child) child$subtree_width,
        numeric(1)
      ))
      
      subtree_width <- max(
        width,
        children_width + horizontal_gap
      )
    }
    
    list(
      N = sample_size,
      label = label,
      leaf = leaf,
      leaf_grob = leaf_grob,
      depth = depth,
      width = width,
      height = height,
      subtree_width = subtree_width,
      children = children,
      branch_labels = branch_labels
    )
  }
  
  measured <- measure(tree)
  
  # Maximum node height and sample-label requirements per level.
  level_heights <- numeric()
  level_samples <- logical()
  max_branch_lines <- 1L
  
  collect_sizes <- function(node) {
    level <- node$depth + 1L
    
    if (length(level_heights) < level) {
      level_heights <<- c(level_heights, 0)
      level_samples <<- c(level_samples, FALSE)
    }
    
    level_heights[level] <<- max(
      level_heights[level],
      node$height
    )
    
    level_samples[level] <<- level_samples[level] ||
      (node$leaf && !is.na(node$N))
    
    if (!node$leaf) {
      counts <- vapply(
        strsplit(node$branch_labels, "\n", fixed = TRUE),
        length,
        integer(1)
      )
      
      max_branch_lines <<- max(max_branch_lines, counts)
      invisible(lapply(node$children, collect_sizes))
    }
  }
  
  collect_sizes(measured)
  
  vertical_gap <- max(
    branch_space,
    max_branch_lines * line_height +
      badge_radius + 0.6
  )
  
  # hard override - find something better later
  vertical_gap = branch_space
  
  level_y <- numeric(length(level_heights))
  
  if (length(level_y) > 1L) {
    for (level in 2:length(level_y)) {
      extra_sample_space <- if (
        level_samples[level - 1L]
      ) {
        sample_height
      } else {
        0
      }
      
      level_y[level] <- level_y[level - 1L] -
        level_heights[level - 1L] / 2 -
        vertical_gap -
        extra_sample_space -
        level_heights[level] / 2
    }
  }
  
  # ------------------------------------------------------------
  # Pass 2: position nodes and record branches.
  # ------------------------------------------------------------
  
  nodes <- list()
  edges <- list()
  leaf_grobs <- list()
  
  place <- function(node, x0 = 0) {
    id <- length(nodes) + 1L
    x <- x0 + node$subtree_width / 2
    y <- level_y[node$depth + 1L]
    
    has_plot <- !is.null(node$leaf_grob)
    
    if (has_plot) {
      leaf_grobs[[as.character(id)]] <<- node$leaf_grob
    }
    
    nodes[[id]] <<- data.frame(
      id = id,
      N = node$N,
      x = x,
      y = y,
      width = node$width,
      height = node$height,
      label = node$label,
      type = if (node$leaf) "leaf" else "internal",
      has_plot = has_plot,
      stringsAsFactors = FALSE
    )
    
    if (!node$leaf) {
      child_widths <- vapply(
        node$children,
        function(child) child$subtree_width,
        numeric(1)
      )
      
      used_width <- sum(child_widths) + horizontal_gap
      child_x0 <- x0 +
        (node$subtree_width - used_width) / 2
      
      for (i in seq_along(node$children)) {
        child_id <- place(
          node$children[[i]],
          child_x0
        )
        
        edges[[length(edges) + 1L]] <<- data.frame(
          parent = id,
          child = child_id,
          label = unname(node$branch_labels[i]),
          stringsAsFactors = FALSE
        )
        
        child_x0 <- child_x0 +
          child_widths[i] + horizontal_gap
      }
    }
    
    id
  }
  
  invisible(place(measured))
  node_data <- do.call(rbind, nodes)
  
  # ------------------------------------------------------------
  # Rounded rectangle polygons.
  # ------------------------------------------------------------
  
  rounded_rectangle <- function(node, steps = 12L) {
    radius <- min(
      0.18,
      node$width / 4,
      node$height / 4
    )
    
    centres <- rbind(
      c(
        node$x + node$width / 2 - radius,
        node$y + node$height / 2 - radius
      ),
      c(
        node$x - node$width / 2 + radius,
        node$y + node$height / 2 - radius
      ),
      c(
        node$x - node$width / 2 + radius,
        node$y - node$height / 2 + radius
      ),
      c(
        node$x + node$width / 2 - radius,
        node$y - node$height / 2 + radius
      )
    )
    
    starts <- c(0, pi / 2, pi, 3 * pi / 2)
    
    do.call(
      rbind,
      lapply(seq_len(4L), function(i) {
        angle <- seq(
          starts[i],
          starts[i] + pi / 2,
          length.out = steps
        )
        
        data.frame(
          x = centres[i, 1] + radius * cos(angle),
          y = centres[i, 2] + radius * sin(angle),
          id = node$id,
          type = node$type
        )
      })
    )
  }
  
  polygons <- do.call(
    rbind,
    lapply(seq_len(nrow(node_data)), function(i) {
      rounded_rectangle(node_data[i, ])
    })
  )
  
  # ------------------------------------------------------------
  # Circular node-ID badges.
  # ------------------------------------------------------------
  
  angles <- seq(0, 2 * pi, length.out = 60)
  
  badges <- do.call(
    rbind,
    lapply(seq_len(nrow(node_data)), function(i) {
      node <- node_data[i, ]
      
      data.frame(
        id = node$id,
        x = node$x + badge_radius * cos(angles),
        y = node$y + node$height / 2 +
          badge_radius * sin(angles)
      )
    })
  )
  
  # ------------------------------------------------------------
  # Branch coordinates and labels.
  # ------------------------------------------------------------
  
  edge_data <- NULL
  p <- ggplot2::ggplot()
  
  if (length(edges)) {
    edge_data <- do.call(rbind, edges)
    
    parent <- node_data[
      match(edge_data$parent, node_data$id),
      ,
      drop = FALSE
    ]
    
    child <- node_data[
      match(edge_data$child, node_data$id),
      ,
      drop = FALSE
    ]
    
    edge_data$x <- parent$x
    edge_data$y <- parent$y - parent$height / 2
    
    edge_data$xend <- child$x
    edge_data$yend <- child$y +
      child$height / 2 + badge_radius
    
    edge_data$label_x <- (
      edge_data$x + edge_data$xend
    ) / 2
    
    edge_data$label_y <- (
      edge_data$y + edge_data$yend
    ) / 2
    
    p <- p +
      ggplot2::geom_segment(
        data = edge_data,
        ggplot2::aes(
          x = x,
          y = y,
          xend = xend,
          yend = yend
        ),
        colour = "#666666",
        linewidth = 0.5
      ) +
      ggplot2::geom_label(
        data = edge_data,
        ggplot2::aes(
          x = label_x,
          y = label_y,
          label = label
        ),
        size = text_size * 0.85,
        family = "sans",
        fill = "white",
        linewidth = 0,
        label.padding = grid::unit(0.1, "lines")
      )
  }
  
  # ------------------------------------------------------------
  # Draw nodes and parameter text.
  # ------------------------------------------------------------
  
  leaf_data <- node_data[
    node_data$type == "leaf" & !is.na(node_data$N),
    ,
    drop = FALSE
  ]
  
  text_data <- node_data[
    !node_data$has_plot,
    ,
    drop = FALSE
  ]
  
  p <- p +
    ggplot2::geom_polygon(
      data = polygons,
      ggplot2::aes(
        x = x,
        y = y,
        group = id,
        fill = type
      ),
      colour = "#454545",
      linewidth = 0.5
    ) +
    ggplot2::scale_fill_manual(
      values = c(
        internal = inner_fill,
        leaf = leaf_fill
      ),
      guide = "none"
    )
  
  if (nrow(text_data)) {
    p <- p +
      ggfittext::geom_fit_text(
        data = text_data,
        ggplot2::aes(
          xmin = x - width / 2,
          xmax = x + width / 2,
          ymin = y - height / 2,
          ymax = y + height / 2 - badge_radius,
          label = label
        ),
        size = text_size * points_per_mm,
        min.size = 0,
        grow = FALSE,
        reflow = FALSE,
        padding.x = grid::unit(2, "mm"),
        padding.y = grid::unit(1.5, "mm"),
        family = "sans",
        lineheight = 1.05
      )
  }
  
  # ------------------------------------------------------------
  # Insert ggplots inside leaves.
  # ------------------------------------------------------------
  
  for (node_id in names(leaf_grobs)) {
    node <- node_data[
      node_data$id == as.integer(node_id),
      ,
      drop = FALSE
    ]
    
    p <- p +
      ggplot2::annotation_custom(
        grob = leaf_grobs[[node_id]],
        xmin = node$x - node$width / 2 +
          leaf_plot_padding,
        xmax = node$x + node$width / 2 -
          leaf_plot_padding,
        ymin = node$y - node$height / 2 +
          leaf_plot_padding,
        ymax = node$y + node$height / 2 -
          badge_radius - leaf_plot_padding
      )
  }
  
  # ------------------------------------------------------------
  # Sample sizes and overlaid ID badges.
  # ------------------------------------------------------------
  
  if (nrow(leaf_data)) {
    p <- p +
      ggplot2::geom_text(
        data = leaf_data,
        ggplot2::aes(
          x = x,
          y = y - height / 2 - sample_gap,
          label = paste0("N=", N)
        ),
        vjust = 1,
        size = text_size * 0.85,
        family = "sans"
      )
  }
  
  p <- p +
    ggplot2::geom_polygon(
      data = badges,
      ggplot2::aes(
        x = x,
        y = y,
        group = id
      ),
      fill = "white",
      colour = "#454545",
      linewidth = 0.5
    ) +
    ggfittext::geom_fit_text(
      data = node_data,
      ggplot2::aes(
        xmin = x - badge_radius * 0.7,
        xmax = x + badge_radius * 0.7,
        ymin = y + height / 2 -
          badge_radius * 0.7,
        ymax = y + height / 2 +
          badge_radius * 0.7,
        label = id
      ),
      size = text_size * points_per_mm * 0.8,
      min.size = 0,
      grow = FALSE,
      reflow = FALSE,
      padding.x = grid::unit(0, "mm"),
      padding.y = grid::unit(0, "mm"),
      family = "sans"
    )
  
  # ------------------------------------------------------------
  # Plot bounds and recommended export dimensions.
  # ------------------------------------------------------------
  
  bottom <- min(
    node_data$y - node_data$height / 2
  )
  
  if (nrow(leaf_data)) {
    bottom <- min(
      bottom,
      leaf_data$y - leaf_data$height / 2 -
        sample_height
    )
  }
  
  top <- max(
    node_data$y + node_data$height / 2 +
      badge_radius
  )
  
  left <- min(
    node_data$x - node_data$width / 2
  )
  
  right <- max(
    node_data$x + node_data$width / 2
  )
  
  x_limits <- c(left - 0.4, right + 0.4)
  y_limits <- c(bottom - 0.3, top + 0.3)
  
  p <- p +
    ggplot2::coord_equal(
      xlim = x_limits,
      ylim = y_limits,
      expand = FALSE,
      clip = "off"
    ) +
    ggplot2::theme_void() +
    ggplot2::theme(
      plot.margin = ggplot2::margin(
        15, 15, 15, 15
      )
    )
  
  # list(
  #   plot = p,
  #   nodes = node_data,
  #   edges = edge_data,
  #   depth = length(level_heights) - 1L,
  #   width = max(
  #     4,
  #     (diff(x_limits) + 1.1) / 2.54
  #   ),
  #   height = max(
  #     3,
  #     (diff(y_limits) + 1.1) / 2.54
  #   )
  #)
  
  return(p)
  
}
