## hclust-like objects and decision trees ------------------------------------

##' Convert hclust-like objects and decision trees to treedata
##'
##' These methods convert hierarchical clustering results and decision trees
##' to a \code{treedata} object, so that the tree and its node data can be
##' manipulated and visualized with the rest of the ecosystem.
##'
##' For hclust-like objects the branch lengths follow the \code{hclust} height
##' convention (a node's distance from the leaves is its \code{height}) and
##' the attribute \code{bl_scale = "hclust_height"} on the \code{phylo}
##' records it; this is the convention used by the \code{dendrogram} layout.
##' \code{hang} controls how far the tips hang below their parent.
##'
##' For decision trees the returned \code{treedata} carries the original node
##' annotations in its data slot: \code{rpart_node} (or \code{party_node}),
##' \code{split}, \code{split_label}, \code{prediction}, \code{n} and, for
##' \code{rpart}, \code{deviance}.
##'
##' @title as.treedata for hclust-like objects and decision trees
##' @name as.treedata-treelike
##' @param tree a tree-like object: an \code{hclust} object (or a
##'   \code{dendrogram}, \code{agnes}, \code{diana}, \code{twins},
##'   \code{linkage} or \code{dendro} object), an \code{rpart} tree or a
##'   \code{partykit} \code{party} tree.
##' @param hang numeric, fraction of the tree height by which the tips hang
##'   below the rest of the tree for hclust-like objects. Use \code{0} for no
##'   hanging.
##' @param ... additional arguments.
##' @return A \code{treedata} object.
##' @importFrom methods new
##' @examples
##' hc <- hclust(dist(USArrests))
##' td <- as.treedata(hc)
##' head(as_tibble(td))
##'
##' if (requireNamespace("rpart", quietly = TRUE)) {
##'   fit <- rpart::rpart(Species ~ ., data = iris,
##'                       control = rpart::rpart.control(cp = 0.2))
##'   td <- as.treedata(fit)
##'   names(as_tibble(td))
##' }
##' @export
as.treedata.hclust <- function(tree, hang = 0.1, ...) {
    if (is.null(hang)) hang <- 0
    phylo <- as.phylo_hclust2(tree, hang = hang)
    attr(phylo, "bl_scale") <- "hclust_height"
    new("treedata", phylo = phylo)
}

##' @rdname as.treedata-treelike
##' @method as.treedata dendrogram
##' @export
as.treedata.dendrogram <- function(tree, hang = 0.1, ...) {
    as.treedata.hclust(stats::as.hclust(tree), hang = hang, ...)
}

##' @rdname as.treedata-treelike
##' @method as.treedata agnes
##' @export
as.treedata.agnes <- function(tree, hang = 0.1, ...) {
    as.treedata.hclust(stats::as.hclust(tree), hang = hang, ...)
}

##' @rdname as.treedata-treelike
##' @method as.treedata diana
##' @export
as.treedata.diana <- function(tree, hang = 0.1, ...) {
    as.treedata.hclust(stats::as.hclust(tree), hang = hang, ...)
}

##' @rdname as.treedata-treelike
##' @method as.treedata twins
##' @export
as.treedata.twins <- function(tree, hang = 0.1, ...) {
    as.treedata.hclust(stats::as.hclust(tree), hang = hang, ...)
}

##' @rdname as.treedata-treelike
##' @method as.treedata linkage
##' @export
as.treedata.linkage <- function(tree, hang = 0.1, ...) {
    as.treedata.hclust(stats::as.hclust(tree), hang = hang, ...)
}

##' @rdname as.treedata-treelike
##' @method as.treedata dendro
##' @export
as.treedata.dendro <- function(tree, hang = 0.1, ...) {
    if (is.null(hang)) hang <- 0
    phylo <- as.phylo.dendro(tree)
    if (hang > 0) {
        d <- ape::node.depth.edgelength(phylo)
        total <- max(d)
        ntip <- length(phylo$tip.label)
        tip_parent <- phylo$edge[match(seq_len(ntip), phylo$edge[, 2L]), 1L]
        parent_height <- total - d[tip_parent]
        attr(phylo, "tip.edge.len") <- hang * total - parent_height
    }
    attr(phylo, "bl_scale") <- "hclust_height"
    new("treedata", phylo = phylo)
}

## rpart ---------------------------------------------------------------------

.format_decision_tree_rule <- function(x) {
    x <- gsub('<=\\s*', '__LE__', x)
    x <- gsub('>=\\s*', '__GE__', x)
    x <- gsub('<\\s*', '< ', x)
    x <- gsub('>\\s*', '> ', x)
    x <- gsub('__LE__', '<= ', x, fixed = TRUE)
    x <- gsub('__GE__', '>= ', x, fixed = TRUE)
    x <- gsub('\\s+', ' ', x)
    trimws(x)
}

## Convert an rpart fit to a phylo tree and its node annotations
.rpart_phylo <- function(object) {
    frame <- object$frame
    node_id <- as.integer(rownames(frame))
    if (is.null(frame) || !nrow(frame) || anyNA(node_id) ||
        anyDuplicated(node_id) || node_id[1L] != 1L) {
        stop("Invalid rpart object: expected a frame with root node 1.", call. = FALSE)
    }

    is_leaf <- frame$var == "<leaf>"
    leaf_rows <- which(is_leaf)
    split_rows <- which(!is_leaf)
    if (!length(split_rows)) {
        stop("Cannot plot an rpart tree with no splits.", call. = FALSE)
    }
    n_tip <- length(leaf_rows)
    phylo_node <- integer(nrow(frame))
    phylo_node[leaf_rows] <- seq_len(n_tip)
    phylo_node[split_rows] <- n_tip + seq_along(split_rows)

    parent_rows <- match(node_id[-1L] %/% 2L, node_id)
    if (anyNA(parent_rows)) {
        stop("Invalid rpart object: a node has no parent in the frame.", call. = FALSE)
    }
    edge <- cbind(phylo_node[parent_rows], phylo_node[-1L])

    prediction <- frame$yval
    ylevels <- attr(object, 'ylevels')
    if (!is.null(ylevels)) {
        prediction <- ylevels[as.integer(frame$yval)]
    }
    tip_label <- paste0(as.character(prediction[leaf_rows]),
                        " (n=", frame$n[leaf_rows], ")")
    tip_label <- make.unique(tip_label)
    split_label <- rep("<leaf>", nrow(frame))
    lab <- labels(object, collapse = FALSE, minlength = 0L)
    split_label[split_rows] <- .format_decision_tree_rule(paste0(
        as.character(frame$var[split_rows]), ": ",
        lab[split_rows, 1L], " | ", lab[split_rows, 2L]
    ))
    tree <- structure(
        list(
            edge = edge,
            edge.length = rep(1, nrow(edge)),
            tip.label = tip_label,
            Nnode = length(split_rows),
            node.label = split_label[split_rows]
        ),
        class = "phylo"
    )
    list(tree = tree, frame = frame, node_id = node_id,
         phylo_node = phylo_node, prediction = prediction,
         split_label = split_label)
}

##' @rdname as.treedata-treelike
##' @method as.treedata rpart
##' @export
as.treedata.rpart <- function(tree, ...) {
    converted <- .rpart_phylo(tree)
    data <- tibble::tibble(
        node = converted$phylo_node,
        rpart_node = converted$node_id,
        split = converted$frame$var,
        split_label = converted$split_label,
        prediction = converted$prediction,
        n = converted$frame$n,
        deviance = converted$frame$dev
    )
    new("treedata", phylo = converted$tree, data = data)
}

## partykit ------------------------------------------------------------------

## Collect topology from a partykit partynode
.collect_party_nodes <- function(node, parent = NA_integer_, state) {
    raw <- unclass(node)
    is_leaf <- is.null(raw$kids) || !length(raw$kids)
    state$rows[[length(state$rows) + 1L]] <- data.frame(
        id = raw$id,
        parent = parent,
        split_varid = if (is.null(raw$split)) NA_integer_ else raw$split$varid,
        is_leaf = is_leaf
    )

    if (is_leaf) {
        state$leaf_order <- c(state$leaf_order, raw$id)
        state$desc[[as.character(raw$id)]] <- raw$id
        return(raw$id)
    }

    state$split_order <- c(state$split_order, raw$id)
    desc <- unlist(lapply(raw$kids, .collect_party_nodes,
                          parent = raw$id, state = state),
                   use.names = FALSE)
    state$desc[[as.character(raw$id)]] <- desc
    desc
}

## Build a typed prediction vector for partykit nodes
.party_prediction_vector <- function(template, n) {
    if (is.factor(template)) {
        factor(rep(NA_character_, n), levels = levels(template))
    } else if (is.numeric(template)) {
        rep(NA_real_, n)
    } else if (is.logical(template)) {
        rep(NA, n)
    } else {
        rep(NA_character_, n)
    }
}

## Does the party data carry a survival response?
.has_surv_response <- function(data) {
    any(vapply(data, function(x) inherits(x, 'Surv'), logical(1)))
}

## Format a decision-tree tip label from prediction and sample count
.party_tip_label <- function(prediction, n) {
    pred_chr <- as.character(prediction)
    ifelse(is.na(pred_chr),
           paste0('n=', n),
           paste0(pred_chr, ' (n=', n, ')'))
}

## Convert a partykit tree to a phylo tree and its node annotations
.party_phylo <- function(object) {
    state <- new.env(parent = emptyenv())
    state$rows <- list()
    state$leaf_order <- integer()
    state$split_order <- integer()
    state$desc <- list()
    .collect_party_nodes(object$node, state = state)

    rows <- do.call(rbind, state$rows)
    if (!nrow(rows) || !length(state$split_order)) {
        stop("Cannot plot a partykit tree with no splits.", call. = FALSE)
    }

    data <- partykit::data_party(object)
    var_names <- names(data)
    split <- rep("<leaf>", nrow(rows))
    split_label <- split
    idx <- match(state$split_order, rows$id)
    split[idx] <- var_names[rows$split_varid[idx]]
    split_map <- list()
    collect_split_labels <- function(node) {
        raw <- unclass(node)
        if (!is.null(raw$split)) {
            sp <- tryCatch(partykit::character_split(raw$split, data = data),
                           error = function(e) NULL)
            if (is.null(sp)) {
                label <- var_names[raw$split$varid]
            } else if (is.null(sp$levels) || !length(sp$levels)) {
                label <- sp$name
            } else {
                label <- paste0(sp$name, ": ", paste(sp$levels, collapse = ' | '))
            }
            split_map[[as.character(raw$id)]] <<- .format_decision_tree_rule(label)
        }
        if (!is.null(raw$kids) && length(raw$kids)) {
            invisible(lapply(raw$kids, collect_split_labels))
        }
    }
    collect_split_labels(object$node)
    split_label[idx] <- unlist(split_map[as.character(state$split_order)], use.names = FALSE)

    node_assign <- as.integer(stats::predict(object, newdata = data, type = "node"))
    response <- stats::predict(object, newdata = data, type = "response")
    if (is.matrix(response) || is.data.frame(response)) {
        response <- apply(response, 1L, function(x) paste(names(x), x, sep = "=", collapse = ", "))
    }

    is_modelparty <- inherits(object, 'modelparty')
    ## A Surv response has no single value to print, so its tips show only `n`.
    is_surv <- .has_surv_response(data)
    prediction <- .party_prediction_vector(response, nrow(rows))
    n <- integer(nrow(rows))
    leaf_idx <- match(state$leaf_order, rows$id)
    for (i in seq_along(state$leaf_order)) {
        id <- state$leaf_order[i]
        hit <- which(node_assign == id)
        n[leaf_idx[i]] <- length(hit)
        if (length(hit) && !is_surv) {
            vals <- response[hit]
            if (is_modelparty && length(unique(vals)) > 1L) {
                prediction[leaf_idx[i]] <- sprintf('%.3f..%.3f', min(vals), max(vals))
            } else {
                prediction[leaf_idx[i]] <- vals[1L]
            }
        }
    }
    for (i in seq_len(nrow(rows))) {
        desc <- state$desc[[as.character(rows$id[i])]]
        n[i] <- sum(node_assign %in% desc)
    }

    n_tip <- length(state$leaf_order)
    phylo_node <- stats::setNames(integer(nrow(rows)), rows$id)
    phylo_node[as.character(state$leaf_order)] <- seq_len(n_tip)
    phylo_node[as.character(state$split_order)] <- n_tip + seq_along(state$split_order)
    edge_rows <- !is.na(rows$parent)
    edge <- cbind(phylo_node[as.character(rows$parent[edge_rows])],
                  phylo_node[as.character(rows$id[edge_rows])])

    tip_label <- .party_tip_label(prediction[leaf_idx], n[leaf_idx])
    tip_label <- make.unique(tip_label)
    tree <- structure(
        list(
            edge = edge,
            edge.length = rep(1, nrow(edge)),
            tip.label = tip_label,
            Nnode = length(state$split_order),
            node.label = split_label[idx]
        ),
        class = "phylo"
    )

    list(
        tree = tree,
        rows = rows,
        phylo_node = unname(phylo_node),
        split = split,
        split_label = split_label,
        prediction = prediction,
        n = n
    )
}

##' @rdname as.treedata-treelike
##' @method as.treedata party
##' @export
as.treedata.party <- function(tree, ...) {
    converted <- .party_phylo(tree)
    data <- tibble::tibble(
        node = converted$phylo_node,
        party_node = converted$rows$id,
        split = converted$split,
        split_label = converted$split_label,
        prediction = converted$prediction,
        n = converted$n
    )
    new("treedata", phylo = converted$tree, data = data)
}
