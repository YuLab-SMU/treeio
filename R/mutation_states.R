#' Tip mutation states from branch annotations
#'
#' Reconstructs the allele at every variable site for every tip by walking
#' from the root to each tip and applying the mutations stored on the branches.
#' Mutations are read from the \code{branch_attrs} column produced by
#' \code{read.nextstrain.json()}.
#'
#' @param x a \code{treedata} object with a \code{branch_attrs} column, or a
#'   tree data frame (for example the data of a \code{ggtree} plot) with
#'   \code{node}, \code{parent} and \code{branch_attrs} columns.
#' @param genes optional character vector of gene names to keep. By default
#'   all genes are used.
#' @return a tibble with columns \code{label}, \code{gene}, \code{position},
#'   \code{reference} and \code{state}, with one row per tip and variable site.
#' @export
#' @examples
#' tr <- read.nextstrain.json(
#'   system.file("extdata", "nextstrain.json", "mutations_v2.json", package="treeio")
#' )
#' mutation_states(tr)
mutation_states <- function(x, genes = NULL) {
    if (inherits(x, "treedata")) {
        phylo <- x@phylo
        d <- as.data.frame(tidytree::as_tibble(x))
        tip_nodes <- seq_len(ape::Ntip(phylo))
        tip_labels <- phylo$tip.label
    } else if (is.data.frame(x)) {
        d <- as.data.frame(x)
        if (!all(c("node", "parent", "branch_attrs") %in% colnames(d))) {
            stop("`x` should contain node, parent and branch_attrs columns",
                 call. = FALSE)
        }
        if ("isTip" %in% colnames(d)) {
            is_tip <- as.logical(d$isTip)
        } else {
            is_tip <- !d$node %in% d$parent
        }
        tip_rows <- which(is_tip)
        if (!length(tip_rows)) {
            stop("no tips found in the tree data", call. = FALSE)
        }
        tip_nodes <- d$node[tip_rows]
        tip_labels <- if ("label" %in% colnames(d)) {
            as.character(d$label[tip_rows])
        } else {
            as.character(tip_nodes)
        }
    } else {
        stop("`x` should be a treedata object or a tree data frame",
             call. = FALSE)
    }
    if (!"branch_attrs" %in% colnames(d)) {
        stop("`x` has no `branch_attrs` column", call. = FALSE)
    }
    row_of_node <- match(tip_nodes, d$node)
    if (anyNA(row_of_node)) {
        stop("some tip nodes were not found in the tree data", call. = FALSE)
    }

    parse_one <- function(s) {
        s <- trimws(as.character(s))
        m <- regexec("^([A-Za-z\\-\\*])([0-9]+)([A-Za-z\\-\\*])$", s)
        r <- regmatches(s, m)[[1]]
        if (length(r) < 4) return(NULL)
        data.frame(mutation = s, ref = r[2], position = as.integer(r[3]),
                   alt = r[4], stringsAsFactors = FALSE)
    }

    node_records <- vector("list", nrow(d))
    unparsed <- 0L
    for (i in seq_len(nrow(d))) {
        ba <- d$branch_attrs[[i]]
        if (is.null(ba) || is.null(ba$mutations)) next
        muts <- ba$mutations
        if (is.character(muts)) {
            muts <- list(nuc = muts)
        } else if (!is.list(muts)) {
            next
        }
        gene_names <- names(muts)
        if (is.null(gene_names)) gene_names <- rep("nuc", length(muts))
        gene_names[!nzchar(gene_names)] <- "nuc"
        for (j in seq_along(muts)) {
            gene <- gene_names[j]
            if (!is.null(genes) && !gene %in% genes) next
            vals <- muts[[j]]
            if (!length(vals)) next
            parsed <- lapply(vals, parse_one)
            ok <- !vapply(parsed, is.null, logical(1))
            unparsed <- unparsed + sum(!ok)
            if (any(ok)) {
                rec <- do.call(rbind, parsed[ok])
                rec$gene <- gene
                node_records[[i]] <- rbind(node_records[[i]], rec)
            }
        }
    }
    if (unparsed > 0) {
        warning(unparsed, " mutation string(s) could not be parsed and were ignored",
                call. = FALSE)
    }
    all_rec <- do.call(rbind, node_records)
    if (is.null(all_rec) || !nrow(all_rec)) {
        return(tibble::tibble(label = character(), gene = character(),
                              position = integer(), reference = character(),
                              state = character()))
    }
    all_rec$site <- paste(all_rec$gene, all_rec$position, sep = ":")
    for (i in seq_len(nrow(d))) {
        if (!is.null(node_records[[i]])) {
            node_records[[i]]$site <- paste(node_records[[i]]$gene,
                                            node_records[[i]]$position,
                                            sep = ":")
        }
    }

    ref_tab <- stats::aggregate(list(n = rep(1L, nrow(all_rec))),
                                by = list(site = all_rec$site,
                                          ref = all_rec$ref), FUN = sum)
    ref_tab <- ref_tab[order(ref_tab$site, -ref_tab$n), , drop = FALSE]
    refs <- ref_tab[!duplicated(ref_tab$site), , drop = FALSE]
    ref_map <- stats::setNames(refs$ref, refs$site)

    sites <- unique(all_rec[, c("gene", "position", "site"), drop = FALSE])
    sites$reference <- unname(ref_map[sites$site])
    sites <- sites[order(sites$gene, sites$position), , drop = FALSE]

    parent_row <- match(d$parent, d$node)
    path_rows <- function(start) {
        out <- integer(0)
        k <- start
        repeat {
            out <- c(out, k)
            pk <- parent_row[k]
            if (is.na(pk) || pk == k) break
            k <- pk
            if (length(out) > nrow(d) + 1L) break
        }
        rev(out)
    }

    site_ids <- sites$site
    res <- vector("list", length(tip_nodes))
    for (i in seq_along(tip_nodes)) {
        state <- ref_map[site_ids]
        path <- path_rows(row_of_node[i])
        for (ri in path) {
            rec <- node_records[[ri]]
            if (!is.null(rec)) {
                state[rec$site] <- rec$alt
            }
        }
        res[[i]] <- data.frame(
            label = tip_labels[i],
            gene = sites$gene,
            position = sites$position,
            reference = sites$reference,
            state = unname(state[site_ids]),
            stringsAsFactors = FALSE
        )
    }
    tibble::as_tibble(do.call(rbind, res))
}
