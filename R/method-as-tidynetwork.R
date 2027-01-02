## Conversion between tidynetwork and network objects from ape and phangorn.

#' Convert between tidynetwork and ape/phangorn network objects
#'
#' @param network an `evonet` (ape) or `networx` (phangorn) object
#' @param x a `tidynetwork` object
#' @param ... additional parameters
#' @return a converted object
#' @rdname as.tidynetwork
#' @method as.tidynetwork evonet
#' @export
as.tidynetwork.evonet <- function(network, ...) {
    x <- network
    ntips <- ape::Ntip(x)
    nnode <- x$Nnode
    ids <- seq_len(as.integer(ntips + nnode))

    node_label <- rep(NA_character_, length(ids))
    node_label[seq_len(ntips)] <- as.character(x$tip.label)
    if (!is.null(x$node.label))
        node_label[seq_len(nnode) + ntips] <- as.character(x$node.label)

    retic <- x$reticulation
    if (is.null(retic))
        retic <- matrix(integer(0), ncol = 2)
    retic <- as.matrix(retic)

    hybrid_ids <- if (nrow(retic)) as.integer(retic[, 2L]) else integer(0)
    nodes <- tibble::tibble(
        node = ids,
        label = node_label,
        isTip = ids <= ntips,
        is_hybrid = ids %in% hybrid_ids
    )

    edge <- x$edge
    n_edge <- nrow(edge)
    n_ret <- nrow(retic)
    from <- c(as.integer(edge[, 1L]),
              if (n_ret) as.integer(retic[, 1L]) else integer(0))
    to <- c(as.integer(edge[, 2L]),
            if (n_ret) as.integer(retic[, 2L]) else integer(0))
    length <- c(if (is.null(x$edge.length)) rep(NA_real_, n_edge)
                else as.numeric(x$edge.length),
                rep(NA_real_, n_ret))
    gamma <- rep(NA_real_, length(from))
    edge_type <- c(ifelse(as.integer(edge[, 2L]) %in% hybrid_ids,
                          "hybrid_major", "tree"),
                   rep("hybrid_minor", n_ret))

    edges <- tibble::tibble(
        from = from,
        to = to,
        length = length,
        gamma = gamma,
        edge_type = edge_type
    )

    tidytree::tidynetwork(nodes, edges, type = "explicit",
                          rooted = TRUE, directed = TRUE)
}

#' @rdname as.tidynetwork
#' @method as.tidynetwork networx
#' @export
as.tidynetwork.networx <- function(network, ...) {
    x <- network
    ntips <- ape::Ntip(x)
    nnode <- x$Nnode
    ids <- seq_len(as.integer(ntips + nnode))

    node_label <- rep(NA_character_, length(ids))
    node_label[seq_len(ntips)] <- as.character(x$tip.label)
    if (!is.null(x$node.label))
        node_label[seq_len(nnode) + ntips] <- as.character(x$node.label)

    nodes <- tibble::tibble(
        node = ids,
        label = node_label,
        isTip = ids <= ntips,
        is_hybrid = rep(FALSE, length(ids))
    )

    edge <- x$edge
    edges <- tibble::tibble(
        from = as.integer(edge[, 1L]),
        to = as.integer(edge[, 2L]),
        length = if (is.null(x$edge.length)) rep(NA_real_, nrow(edge))
                 else as.numeric(x$edge.length),
        gamma = rep(NA_real_, nrow(edge)),
        edge_type = rep("split", nrow(edge))
    )
    if (!is.null(x$splitIndex))
        edges$split_id <- as.integer(x$splitIndex)

    tidytree::tidynetwork(nodes, edges, type = "split",
                          rooted = FALSE, directed = FALSE,
                          splits = x$splits)
}

#' @rdname as.tidynetwork
#' @method as.evonet tidynetwork
#' @importFrom ape as.evonet
#' @export
as.evonet.tidynetwork <- function(x, ...) {
    if (!inherits(x, "tidynetwork"))
        stop("`x` must be a tidynetwork object", call. = FALSE)
    if (!identical(x$type, "explicit"))
        stop("as.evonet() requires an explicit tidynetwork", call. = FALSE)

    y <- .canonicalize_tidynetwork(x)
    nodes <- y$nodes[order(y$nodes$node), , drop = FALSE]
    edges <- y$edges

    is_ret <- edges$edge_type == "hybrid_minor"
    tree_e <- edges[!is_ret, , drop = FALSE]
    ret_e <- edges[is_ret, , drop = FALSE]

    edge_mat <- cbind(as.integer(tree_e$from), as.integer(tree_e$to))
    retic_mat <- cbind(from = as.integer(ret_e$from),
                       to = as.integer(ret_e$to))

    tip.labels <- nodes$label[nodes$isTip]
    node.labels <- nodes$label[!nodes$isTip]

    out <- list(edge = edge_mat,
                tip.label = tip.labels,
                Nnode = as.integer(sum(!nodes$isTip)))
    if (!all(is.na(tree_e$length)))
        out$edge.length <- as.numeric(tree_e$length)
    if (!all(is.na(node.labels))) {
        node.labels[is.na(node.labels)] <- ""
        out$node.label <- as.character(node.labels)
    }
    out$reticulation <- retic_mat
    class(out) <- c("evonet", "phylo")
    out
}

## as.networx is a generic from the suggested package phangorn; its method is
## registered dynamically in .onLoad() (see zzz.R).
#' @noRd
as.networx.tidynetwork <- function(x, ...) {
    if (!inherits(x, "tidynetwork"))
        stop("`x` must be a tidynetwork object", call. = FALSE)
    if (!identical(x$type, "split"))
        stop("as.networx() requires a split tidynetwork", call. = FALSE)

    y <- .canonicalize_tidynetwork(x)
    nodes <- y$nodes[order(y$nodes$node), , drop = FALSE]
    edges <- y$edges

    if (is.null(y$splits))
        stop("converting to networx requires `splits`", call. = FALSE)
    if (!"split_id" %in% names(edges))
        stop("converting to networx requires a `split_id` column", call. = FALSE)

    out <- list(edge = cbind(as.integer(edges$from), as.integer(edges$to)),
                tip.label = nodes$label[nodes$isTip],
                Nnode = as.integer(sum(!nodes$isTip)),
                splitIndex = as.integer(edges$split_id),
                edge.length = as.numeric(edges$length),
                splits = y$splits)
    class(out) <- c("networx", "phylo")
    out
}

.canonicalize_tidynetwork <- function(x) {
    nd <- x$nodes
    ed <- x$edges
    old <- c(nd$node[nd$isTip], nd$node[!nd$isTip])
    if (identical(as.integer(old), seq_along(old))) {
        ## node ids are already canonical (tips 1..n_tip, then internal nodes)
        x$nodes <- nd[order(nd$node), , drop = FALSE]
        class(x) <- "tidynetwork"
        return(x)
    }

    map <- stats::setNames(seq_along(old), as.character(old))

    nd$node <- unname(map[as.character(nd$node)])
    ed$from <- unname(map[as.character(ed$from)])
    ed$to <- unname(map[as.character(ed$to)])

    if (!is.null(x$splits)) {
        sp_attr <- attributes(x$splits)
        sp <- lapply(x$splits,
                     function(s) unname(map[as.character(s)]))
        attributes(sp) <- sp_attr
        if (!is.null(sp_attr$cycle))
            attr(sp, "cycle") <- unname(map[as.character(sp_attr$cycle)])
        x$splits <- sp
    }

    x$nodes <- nd[order(nd$node), , drop = FALSE]
    x$edges <- ed
    class(x) <- "tidynetwork"
    x
}
