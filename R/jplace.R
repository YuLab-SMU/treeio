##' read jplace file
##'
##'
##' @title read.jplace
##' @param file jplace file
##' @return \code{jplace} instance
##' @importFrom jsonlite fromJSON
##' @export
##' @author Guangchuang Yu
##' @examples
##' jp <- system.file("extdata", "sample.jplace", package="treeio")
##' read.jplace(jp)
read.jplace <- function(file) {
    fields <- tree <- placements <- NULL
    version <- metadata <- NULL
    jtree <- fromJSON(file)
    phylo <- jplace_treetext_to_phylo(jtree$tree)
    placements <- extract.placement(jtree, phylo)
    info <- c(jtree$metadata, version=jtree$version, parser = "read.jplace")
    res <- new("jplace",
        treetext   = jtree$tree,
        phylo      = phylo,
        placements = placements,
        info       = info,
        file       = filename(file)
        )

    res@data <- summarize_placement(res)
    return(res)
}

##' @importFrom dplyr summarize
##' @importFrom dplyr mutate
##' @importFrom dplyr group_by
##' @importFrom dplyr n
summarize_placement <- function(tree) {
    ids <- tibble(node = nodeIds(tree, internal.only = FALSE))
    place <- get.placements(tree, by = "best")
    if (is.null(place) || nrow(place) == 0L || !"node" %in% names(place)) {
        ids$nplace <- 0L
        return(ids[, c("node", "nplace")])
    }
    tab <- tabulate(match(place$node, ids$node), nbins = nrow(ids))
    tibble(node = ids$node, nplace = as.integer(tab))
}

##' @method get.placements jplace
##' @param by one of 'best' and 'all'
##' @details The `node` column is the node number of the reference tree, that
##' is the node the branch leads to (a tip or an internal node, numbered
##' 1:Ntip for the tips and Ntip+1:Ntip+Nnode for the internal nodes). It is
##' translated from the `edge_num` of the jplace file, which EPA and pplacer
##' number by a post-order traversal of the tree; `edgeNum2nodeNum()` does
##' that translation, #22
##' @export
##' @rdname get-placements
##' @importFrom dplyr group_by
##' @importFrom dplyr filter
get.placements.jplace <- function(tree, by="best", ...) {
    placements <- tree@placements
    if (nrow(placements) == 0L || !'likelihood' %in% names(placements))
        return(placements)

    if (by == "best") {
        placements <- group_by(placements, .data$name) %>%
            filter(.data$likelihood == min(.data$likelihood)) %>%
            dplyr::ungroup()
    }
    return(placements)
}

.extract_nm_vec <- function(nm) {
    if (is.matrix(nm) || is.data.frame(nm)) {
        return(as.character(nm[, 1L]))
    }
    if (is.list(nm)) {
        return(vapply(nm, function(x) as.character(x[1L]), character(1)))
    }
    as.character(nm)
}

getplacedf <- function(places, nm) {
    p_mat <- if (is.matrix(places)) places else matrix(places, nrow = 1L)
    nplaces <- nrow(p_mat)
    tmpn <- .extract_nm_vec(nm)
    nmsize <- length(tmpn)
    idx <- rep.int(seq_len(nplaces), nmsize)
    rep_mat <- p_mat[idx, , drop = FALSE]
    out <- vector("list", ncol(rep_mat) + 1L)
    out[[1L]] <- rep(tmpn, each = nplaces)
    for (j in seq_len(ncol(rep_mat))) {
        col_j <- rep_mat[, j]
        out[[j + 1L]] <- if (is.character(col_j) && is_numeric(col_j[!is.na(col_j)])) {
            as.numeric(col_j)
        } else {
            col_j
        }
    }
    names(out) <- c("name", paste0("V", seq_len(ncol(rep_mat))))
    as.data.frame(out, stringsAsFactors = FALSE)
}


mergenm <- function(n, nm){
    ## merge the n and nm.
    ## it is impossible that n and nm is empty simultaneously,
    ## so we will keep the column not NULL.
    if(is.null(n)&&!is.null(nm)) {return(nm)}
    if(is.null(nm)&&!is.null(n)) {return(n)}
    if(is.null(n)&&is.null(nm)){ 
        stop("the placements of jplace should have corresponding name!")
    }
    c(.extract_nm_vec(n), .extract_nm_vec(nm))
}


extract.placement <- function(object, phylo) {
    fields <- as.character(object$fields)
    placements <- object$placements
    empty_out <- function() {
        cols <- vector("list", length(fields) + 2L)
        cols[[1L]] <- character(0)
        for (j in seq_along(fields)) cols[[j + 1L]] <- numeric(0)
        cols[[length(fields) + 2L]] <- integer(0)
        names(cols) <- c("name", fields, "node")
        as_tibble(cols)
    }

    if (is.null(placements) || length(placements) == 0L ||
        (is.data.frame(placements) && nrow(placements) == 0L)) {
        return(empty_out())
    }

    p_list <- placements$p
    if (is.null(p_list) || length(p_list) == 0L) {
        return(empty_out())
    }

    if (ncol(placements) == 2L) {
        nameidx <- match("p", colnames(placements))
        nm_list <- placements[[setdiff(seq_len(2L), nameidx)[1L]]]
    } else if (ncol(placements) == 3L) {
        nm_list <- mapply(mergenm, placements$n, placements$nm, SIMPLIFY = FALSE)
    } else {
        stop("Unsupported jplace `placements` structure with ", ncol(placements), " columns.")
    }

    k_fields <- length(fields)
    n_items <- length(p_list)
    nm_vecs <- lapply(nm_list, .extract_nm_vec)
    nm_sizes <- lengths(nm_vecs)
    p_mats <- lapply(p_list, function(p) {
        if (is.matrix(p)) p else matrix(p, nrow = 1L, ncol = k_fields)
    })
    p_nrows <- vapply(p_mats, nrow, integer(1))
    tot_rows <- sum(p_nrows * nm_sizes)
    if (tot_rows == 0L) {
        return(empty_out())
    }

    ## Expand each p_mat `nm_sizes[i]` times in one contiguous matrix allocation
    expanded_mats <- vector("list", n_items)
    expanded_names <- vector("list", n_items)
    for (i in seq_len(n_items)) {
        ns <- nm_sizes[i]
        nr <- p_nrows[i]
        if (ns == 1L) {
            expanded_mats[[i]] <- p_mats[[i]]
            expanded_names[[i]] <- rep.int(nm_vecs[[i]], nr)
        } else {
            expanded_mats[[i]] <- p_mats[[i]][rep.int(seq_len(nr), ns), , drop = FALSE]
            expanded_names[[i]] <- rep(nm_vecs[[i]], each = nr)
        }
    }

    big_mat <- do.call(rbind, expanded_mats)
    name_vec <- unlist(expanded_names, use.names = FALSE)

    out_cols <- vector("list", k_fields + 1L)
    out_cols[[1L]] <- name_vec
    for (j in seq_len(k_fields)) {
        col_j <- big_mat[, j]
        if (is.character(col_j)) {
            nz <- col_j[!is.na(col_j)]
            if (length(nz) == 0L || is_numeric(nz)) {
                col_j <- as.numeric(col_j)
            }
        }
        out_cols[[j + 1L]] <- col_j
    }
    names(out_cols) <- c("name", fields)
    place.df <- as_tibble(out_cols)

    edgeNum.df <- attr(phylo, "edgeNum")
    if (!is.null(edgeNum.df) && "edge_num" %in% names(place.df)) {
        m <- match(place.df$edge_num, edgeNum.df$edgeNum)
        keep <- !is.na(m)
        place.df <- place.df[keep, , drop = FALSE]
        place.df$node <- as.integer(edgeNum.df$node[m[keep]])
        ## Match legacy column ordering: edge_num first, then name, remaining fields, node
        other_fields <- setdiff(colnames(place.df), c("edge_num", "name", "node"))
        place.df <- place.df[, c("edge_num", "name", other_fields, "node"), drop = FALSE]
    } else {
        place.df$node <- rep(NA_integer_, nrow(place.df))
    }

    as_tibble(place.df)
}

getnewplacements <- function(placedf) {
    for (j in seq_len(ncol(placedf))) {
        col_j <- placedf[[j]]
        if (is.character(col_j)) {
            nz <- col_j[!is.na(col_j)]
            if (length(nz) > 0L && is_numeric(nz)) {
                placedf[[j]] <- as.numeric(col_j)
            }
        }
    }
    placedf
}

.drop_tip_jplace_impl <- function(object, tip, ...) {
    params <- list(...)
    if ("interactive" %in% names(params) && isTRUE(params$interactive)) {
        message("The interactive mode is not implemented for jplace object!")
        params$interactive <- FALSE
    }
    res <- build_new_labels(tree = object)
    tree <- res$tree
    old_and_new <- res$node2old_new_lab
    if (is.character(tip)) {
        tip <- unlist(old_and_new[old_and_new$old %in% tip, "new"], use.names = FALSE)
    }
    params$phy <- tree
    params$tip <- tip
    new_tree <- do.call(ape::drop.tip, params)
    if (is.null(new_tree)) {
        return(NULL)
    }

    trans_node_data <- old_new_node_mapping(tree, new_tree)
    old_edgeNum <- attr(object@phylo, "edgeNum")
    new_phylo <- build_new_tree(tree = new_tree, node2old_new_lab = old_and_new)

    if (!is.null(old_edgeNum) && nrow(old_edgeNum) > 0L) {
        m_en <- match(old_edgeNum$node, trans_node_data$old)
        keep_en <- !is.na(m_en)
        upd_edgeNum <- data.frame(
            node = as.integer(trans_node_data$new[m_en[keep_en]]),
            edgeNum = old_edgeNum$edgeNum[keep_en]
        )
        upd_edgeNum <- upd_edgeNum[order(upd_edgeNum$node), , drop = FALSE]
        rownames(upd_edgeNum) <- NULL
        attr(new_phylo, "edgeNum") <- upd_edgeNum
    }
    object@phylo <- new_phylo

    if (nrow(object@placements) > 0L && "node" %in% names(object@placements)) {
        mp <- match(object@placements$node, trans_node_data$old)
        keep_p <- !is.na(mp)
        pl <- object@placements[keep_p, , drop = FALSE]
        pl$node <- as.integer(trans_node_data$new[mp[keep_p]])
        object@placements <- as_tibble(pl)
    }

    if (nrow(object@extraInfo) > 0L) {
        me <- match(object@extraInfo$node, trans_node_data$old)
        keep_e <- !is.na(me)
        ei <- object@extraInfo[keep_e, , drop = FALSE]
        ei$node <- as.integer(trans_node_data$new[me[keep_e]])
        object@extraInfo <- as_tibble(ei)
    }

    object@data <- summarize_placement(object)
    return(object)
}

##' @exportS3Method ape::drop.tip
drop.tip.jplace <- function(phy, tip, ...) {
    .drop_tip_jplace_impl(phy, tip, ...)
}

##' Drop tips from a jplace object while remapping edge placements
##'
##' @rdname drop.tip-jplace
##' @param object A \code{jplace} object.
##' @param tip A character vector of tip labels or integer vector of tip numbers to drop.
##' @param ... Additional arguments passed to \code{\link[ape]{drop.tip}}.
##' @return An updated \code{jplace} object with remapped \code{placements}, \code{edgeNum}, and \code{data}, or \code{NULL} if fewer than 2 tips remain.
##' @aliases drop.tip,jplace-method
##' @importFrom methods setMethod
##' @exportMethod drop.tip
##' @examples
##' jpfile <- system.file("extdata", "sample.jplace", package = "treeio")
##' jp <- read.jplace(jpfile)
##' drop.tip(jp, c("A", "B"))
setMethod("drop.tip", signature(object = "jplace"),
    function(object, tip, ...) {
        .drop_tip_jplace_impl(object, tip, ...)
    }
)



