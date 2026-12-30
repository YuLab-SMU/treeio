.match_phylo_nodes <- function(tr1, tr2) {
    ntip <- Ntip(tr1)
    if (ntip != Ntip(tr2)) {
        stop("number of tips not equals...")
    }
    n_total <- getNodeNum(tr1)
    if (n_total != getNodeNum(tr2)) {
        stop("number of nodes not equals...")
    }
    if (anyDuplicated(tr1$tip.label) || anyDuplicated(tr2$tip.label)) {
        stop("duplicate tip labels are not supported in merge_tree()...")
    }
    idx <- match(tr2$tip.label, tr1$tip.label)
    if (anyNA(idx)) {
        stop("tip names not match...")
    }
    if (nrow(tr1$edge) != nrow(tr2$edge)) {
        stop("tree structure not identical...")
    }

    ## Deterministic 29-bit integer weights per canonical tip:
    ## sums up to 1e7 tips stay well below 2^53, so double addition is 100% exact
    ## and strictly commutative/associative regardless of child rotation order.
    t_seq <- as.double(seq_len(ntip))
    w1 <- ((t_seq * 2654435761) %% 536870909) + 17
    w2 <- ((t_seq * 2246822519) %% 536870923) + 31

    compute_sig <- function(tr, tip_canon) {
        max_id <- max(tr$edge, n_total)
        e <- ape::reorder.phylo(tr, "postorder")$edge
        p_vec <- e[, 1L]
        c_vec <- e[, 2L]

        cnt <- integer(max_id)
        deg <- integer(max_id)
        urank <- integer(max_id)
        mn <- rep.int(ntip + 1L, max_id)
        mx <- integer(max_id)
        h1 <- numeric(max_id)
        h2 <- numeric(max_id)

        tips_i <- seq_len(ntip)
        cnt[tips_i] <- 1L
        mn[tips_i] <- tip_canon
        mx[tips_i] <- tip_canon
        h1[tips_i] <- w1[tip_canon]
        h2[tips_i] <- w2[tip_canon]

        for (k in seq_along(p_vec)) {
            p <- p_vec[k]
            c <- c_vec[k]
            deg[p] <- deg[p] + 1L
            cnt[p] <- cnt[p] + cnt[c]
            h1[p] <- h1[p] + h1[c]
            h2[p] <- h2[p] + h2[c]
            if (mn[c] < mn[p]) mn[p] <- mn[c]
            if (mx[c] > mx[p]) mx[p] <- mx[c]
        }
        for (k in seq_along(p_vec)) {
            p <- p_vec[k]
            c <- c_vec[k]
            if (deg[p] == 1L) {
                urank[p] <- urank[c] + 1L
            }
        }
        nodes <- sort(unique(c(tips_i, p_vec, c_vec)))
        key <- sprintf("%d:%d:%d:%d:%.0f:%.0f",
                       cnt[nodes], urank[nodes], mn[nodes], mx[nodes],
                       h1[nodes], h2[nodes])
        list(nodes = nodes, key = key, max_id = max_id)
    }

    s1 <- compute_sig(tr1, seq_len(ntip))
    s2 <- compute_sig(tr2, idx)
    if (length(s1$nodes) != length(s2$nodes)) {
        stop("tree structure not identical...")
    }

    map_idx <- match(s2$key, s1$key)
    if (anyNA(map_idx) || anyDuplicated(map_idx)) {
        stop("tree structure not identical...")
    }

    map2to1 <- integer(max(s2$max_id, n_total))
    map2to1[s2$nodes] <- s1$nodes[map_idx]
    map2to1[seq_len(ntip)] <- idx

    ## Exact directed edge-set isomorphism check: every edge (u, v) in tr2
    ## must map to an existing edge (map[u], map[v]) in tr1.
    base <- as.double(max(s1$max_id, n_total) + 1L)
    e1_code <- tr1$edge[, 1L] * base + tr1$edge[, 2L]
    e2_code <- map2to1[tr2$edge[, 1L]] * base + map2to1[tr2$edge[, 2L]]
    if (anyNA(match(e2_code, e1_code))) {
        stop("tree structure not identical...")
    }

    cbind(from = s2$nodes, to = map2to1[s2$nodes])
}

.can_coalesce_cols <- function(vl, vr) {
    if (is.list(vl) || is.list(vr)) return(FALSE)
    both <- !is.na(vl) & !is.na(vr)
    if (!any(both)) {
        return(identical(class(vl), class(vr)) || (is.factor(vl) && is.factor(vr)) ||
               all(is.na(vl)) || all(is.na(vr)))
    }
    if (is.numeric(vl) && is.numeric(vr)) {
        return(all(vl[both] == vr[both]))
    }
    if ((is.character(vl) || is.factor(vl)) && (is.character(vr) || is.factor(vr))) {
        return(all(as.character(vl[both]) == as.character(vr[both])))
    }
    identical(class(vl), class(vr)) && all(vl[both] == vr[both])
}

.coalesce_col_pair <- function(vl, vr) {
    if (all(is.na(vl))) return(vr)
    if (all(is.na(vr))) return(vl)
    if (is.factor(vl) && is.factor(vr)) {
        cl <- as.character(vl)
        cr <- as.character(vr)
        take_r <- !is.na(cr)
        cl[take_r] <- cr[take_r]
        return(factor(cl, levels = union(levels(vl), levels(vr))))
    }
    merged <- vl
    take_r <- !is.na(vr)
    merged[take_r] <- vr[take_r]
    merged
}

.join_tree_info <- function(lhs, rhs) {
    if (nrow(lhs) == 0L) return(rhs)
    if (nrow(rhs) == 0L) return(lhs)
    shared <- setdiff(intersect(colnames(lhs), colnames(rhs)), "node")
    if (length(shared) == 0L) {
        return(full_join(lhs, rhs, by = "node"))
    }
    out <- full_join(lhs, rhs, by = "node", suffix = c(".__lhs", ".__rhs"))
    for (col in shared) {
        c_l <- paste0(col, ".__lhs")
        c_r <- paste0(col, ".__rhs")
        vl <- out[[c_l]]
        vr <- out[[c_r]]
        if (.can_coalesce_cols(vl, vr)) {
            out[[col]] <- .coalesce_col_pair(vl, vr)
            out[[c_l]] <- NULL
            out[[c_r]] <- NULL
        } else {
            names(out)[names(out) == c_l] <- paste0(col, ".x")
            names(out)[names(out) == c_r] <- paste0(col, ".y")
        }
    }
    out
}

##' merge two tree object
##'
##'
##' @title merge_tree
##' @param obj1 tree object 1
##' @param obj2 tree object 2
##' @return tree object
##' @importFrom dplyr full_join
##' @export
##' @author Guangchuang Yu
merge_tree <- function(obj1, obj2) {
    if (has.slot(obj1, "extraInfo") == FALSE) {
        stop("input tree object is not supported...")
    }

    if ((is.tree(obj1) & is.tree(obj2)) == FALSE) {
        stop("input should be tree objects...")
    }

    tr1 <- as.phylo(obj1)
    tr2 <- as.phylo(obj2)

    node_map.df <- .match_phylo_nodes(tr1, tr2)

    if (nrow(obj2@data) == 0 && nrow(obj2@extraInfo) == 0)
        return(obj1)

    info2 <- .join_tree_info(obj2@data, obj2@extraInfo)
    info2$node <- as.integer(node_map.df[match(info2$node, node_map.df[, 1L]), 2L])

    ## Coalesce non-conflicting shared columns with obj1@data so as_tibble()
    ## does not produce redundant .x/.y columns when annotations are complementary.
    if (nrow(obj1@data) > 0L && nrow(info2) > 0L) {
        shared_d <- setdiff(intersect(colnames(obj1@data), colnames(info2)), "node")
        if (length(shared_d) > 0L) {
            all_nodes <- sort(unique(c(as.integer(obj1@data$node), info2$node)))
            m1 <- match(all_nodes, obj1@data$node)
            m2 <- match(all_nodes, info2$node)
            coalesced_cols <- character(0)
            merged_vals <- list()
            for (col in shared_d) {
                v1 <- obj1@data[[col]][m1]
                v2 <- info2[[col]][m2]
                if (.can_coalesce_cols(v1, v2)) {
                    coalesced_cols <- c(coalesced_cols, col)
                    merged_vals[[col]] <- .coalesce_col_pair(v1, v2)
                }
            }
            if (length(coalesced_cols) > 0L) {
                ## Expand obj1@data only if info2 adds rows for nodes absent in obj1@data
                if (anyNA(m1)) {
                    new_nodes <- all_nodes[is.na(m1)]
                    pad <- obj1@data[rep(NA_integer_, length(new_nodes)), , drop = FALSE]
                    pad$node <- new_nodes
                    obj1@data <- rbind(obj1@data, pad)
                    m1 <- match(all_nodes, obj1@data$node)
                }
                for (col in coalesced_cols) {
                    obj1@data[[col]][m1] <- merged_vals[[col]]
                    info2[[col]] <- NULL
                }
            }
        }
    }

    if (ncol(info2) > 1L || (ncol(info2) == 1L && nrow(obj1@extraInfo) == 0L && nrow(obj1@data) == 0L)) {
        obj1@extraInfo <- .join_tree_info(obj1@extraInfo, info2)
        obj1@extraInfo$node <- as.integer(obj1@extraInfo$node)
    }

    obj1@file <- c(obj1@file, obj2@file)
    obj1@file <- obj1@file[obj1@file != ""]
    return(obj1)
}
