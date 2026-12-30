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

    ## Flatten all (row_index, gene, raw_mutation) triples without rbind
    n_rows <- nrow(d)
    chunk_cap <- 64L
    chunk_rows <- vector("list", chunk_cap)
    chunk_genes <- vector("list", chunk_cap)
    chunk_muts <- vector("list", chunk_cap)
    n_chunks <- 0L

    ba_col <- d$branch_attrs
    for (i in seq_len(n_rows)) {
        ba <- ba_col[[i]]
        if (is.null(ba) || is.null(ba$mutations)) next
        muts <- ba$mutations
        if (is.character(muts)) {
            muts <- list(nuc = muts)
        } else if (!is.list(muts)) {
            next
        }
        gene_names <- names(muts)
        if (is.null(gene_names)) {
            gene_names <- rep.int("nuc", length(muts))
        } else {
            gene_names[!nzchar(gene_names)] <- "nuc"
        }
        for (j in seq_along(muts)) {
            gene <- gene_names[j]
            if (!is.null(genes) && !gene %in% genes) next
            vals <- muts[[j]]
            nv <- length(vals)
            if (nv == 0L) next
            n_chunks <- n_chunks + 1L
            if (n_chunks > chunk_cap) {
                chunk_cap <- chunk_cap * 2L
                length(chunk_rows) <- chunk_cap
                length(chunk_genes) <- chunk_cap
                length(chunk_muts) <- chunk_cap
            }
            chunk_rows[[n_chunks]] <- rep.int(i, nv)
            chunk_genes[[n_chunks]] <- rep.int(gene, nv)
            chunk_muts[[n_chunks]] <- as.character(vals)
        }
    }

    empty_tbl <- function() {
        tibble::tibble(label = character(), gene = character(),
                       position = integer(), reference = character(),
                       state = character())
    }
    if (n_chunks == 0L) {
        return(empty_tbl())
    }

    seq_c <- seq_len(n_chunks)
    rec_row <- unlist(chunk_rows[seq_c], use.names = FALSE)
    rec_gene <- unlist(chunk_genes[seq_c], use.names = FALSE)
    rec_raw <- trimws(unlist(chunk_muts[seq_c], use.names = FALSE))

    u_raw <- unique(rec_raw)
    u_ok <- !is.na(u_raw) & grepl("^[A-Za-z\\-\\*][0-9]+[A-Za-z\\-\\*]$", u_raw, perl = TRUE)
    m_raw <- match(rec_raw, u_raw)
    ok_vec <- u_ok[m_raw]
    unparsed <- sum(!ok_vec)
    if (unparsed > 0L) {
        warning(unparsed, " mutation string(s) could not be parsed and were ignored",
                call. = FALSE)
    }
    if (!any(ok_vec)) {
        return(empty_tbl())
    }

    u_valid <- u_raw[u_ok]
    nch <- nchar(u_valid)
    u_ref <- substr(u_valid, 1L, 1L)
    u_pos <- as.integer(substr(u_valid, 2L, nch - 1L))
    u_alt <- substr(u_valid, nch, nch)

    v_map <- integer(length(u_raw))
    v_map[u_ok] <- seq_along(u_valid)
    vid <- v_map[m_raw[ok_vec]]

    rec_row <- rec_row[ok_vec]
    rec_gene <- rec_gene[ok_vec]
    rec_ref <- u_ref[vid]
    rec_pos <- u_pos[vid]
    rec_alt <- u_alt[vid]
    rec_site <- paste(rec_gene, rec_pos, sep = ":")

    ## Determine majority reference allele per site (breaking ties alphabetically by ref, matching aggregate)
    sr_key <- paste(rec_site, rec_ref, sep = "\r")
    u_sr <- unique(sr_key)
    sr_counts <- tabulate(match(sr_key, u_sr), nbins = length(u_sr))
    first_sr <- match(u_sr, sr_key)
    sr_site <- rec_site[first_sr]
    sr_ref <- rec_ref[first_sr]
    ord_sr <- order(sr_site, -sr_counts, sr_ref)
    sr_site <- sr_site[ord_sr]
    sr_ref <- sr_ref[ord_sr]
    keep_sr <- !duplicated(sr_site)
    ref_sites <- sr_site[keep_sr]
    ref_alleles <- sr_ref[keep_sr]

    ## Unique sites ordered by (gene, position)
    u_site_idx <- which(!duplicated(rec_site))
    sites_gene <- rec_gene[u_site_idx]
    sites_pos <- rec_pos[u_site_idx]
    sites_key <- rec_site[u_site_idx]
    ord_sites <- order(sites_gene, sites_pos)
    sites_gene <- sites_gene[ord_sites]
    sites_pos <- sites_pos[ord_sites]
    sites_key <- sites_key[ord_sites]
    sites_ref <- ref_alleles[match(sites_key, ref_sites)]

    n_sites <- length(sites_key)
    rec_site_id <- match(rec_site, sites_key)

    ## Index per-node mutations in flat CSR layout
    ord_node <- order(rec_row)
    csr_rows <- rec_row[ord_node]
    csr_site <- rec_site_id[ord_node]
    csr_alt <- rec_alt[ord_node]
    node_counts <- tabulate(csr_rows, nbins = n_rows)
    node_end <- cumsum(node_counts)
    node_start <- node_end - node_counts + 1L

    ## Map tree rows to tip indices (a row may appear >= 1 time in tip_nodes)
    n_tips <- length(tip_nodes)
    tips_at_row <- split(seq_len(n_tips), row_of_node)
    has_tip_at_row <- logical(n_rows)
    has_tip_at_row[as.integer(names(tips_at_row))] <- TRUE

    parent_row <- match(d$parent, d$node)
    is_root <- is.na(parent_row) | parent_row == seq_len(n_rows)
    non_root <- which(!is_root)
    children_of <- vector("list", n_rows)
    if (length(non_root) > 0L) {
        ch_split <- split(non_root, parent_row[non_root])
        children_of[as.integer(names(ch_split))] <- ch_split
    }

    tip_state_mat <- matrix(NA_character_, nrow = n_sites, ncol = n_tips)
    visited_tip <- logical(n_tips)

    roots <- which(is_root)
    if (length(roots) > 0L) {
        cur_state <- sites_ref
        st_cap <- max(64L, n_rows * 2L)
        st_row <- integer(st_cap)
        st_stage <- integer(st_cap)
        st_undo_n <- integer(st_cap)
        sp <- 0L

        undo_cap <- max(64L, length(csr_site))
        undo_site <- integer(undo_cap)
        undo_prev <- character(undo_cap)
        up <- 0L

        visited_row <- logical(n_rows)
        for (r in rev(roots)) {
            sp <- sp + 1L
            st_row[sp] <- r
            st_stage[sp] <- 0L
        }

        while (sp > 0L) {
            ri <- st_row[sp]
            stg <- st_stage[sp]
            n_un <- st_undo_n[sp]
            sp <- sp - 1L

            if (stg == 1L) {
                if (n_un > 0L) {
                    for (u in seq.int(up, up - n_un + 1L, by = -1L)) {
                        cur_state[undo_site[u]] <- undo_prev[u]
                    }
                    up <- up - n_un
                }
                next
            }

            if (visited_row[ri]) next
            visited_row[ri] <- TRUE

            cnt <- node_counts[ri]
            if (cnt > 0L) {
                idx_rng <- node_start[ri]:node_end[ri]
                if (up + cnt > undo_cap) {
                    while (up + cnt > undo_cap) undo_cap <- undo_cap * 2L
                    length(undo_site) <- undo_cap
                    length(undo_prev) <- undo_cap
                }
                for (m_i in idx_rng) {
                    sid <- csr_site[m_i]
                    up <- up + 1L
                    undo_site[up] <- sid
                    undo_prev[up] <- cur_state[sid]
                    cur_state[sid] <- csr_alt[m_i]
                }
            }

            if (has_tip_at_row[ri]) {
                t_idxs <- tips_at_row[[as.character(ri)]]
                tip_state_mat[, t_idxs] <- cur_state
                visited_tip[t_idxs] <- TRUE
            }

            sp <- sp + 1L
            if (sp > st_cap) {
                st_cap <- st_cap * 2L
                length(st_row) <- st_cap
                length(st_stage) <- st_cap
                length(st_undo_n) <- st_cap
            }
            st_row[sp] <- ri
            st_stage[sp] <- 1L
            st_undo_n[sp] <- cnt

            kids <- children_of[[ri]]
            nk <- length(kids)
            if (nk > 0L) {
                if (sp + nk > st_cap) {
                    while (sp + nk > st_cap) st_cap <- st_cap * 2L
                    length(st_row) <- st_cap
                    length(st_stage) <- st_cap
                    length(st_undo_n) <- st_cap
                }
                for (k_i in seq.int(nk, 1L, by = -1L)) {
                    sp <- sp + 1L
                    st_row[sp] <- kids[k_i]
                    st_stage[sp] <- 0L
                    st_undo_n[sp] <- 0L
                }
            }
        }
    }

    ## Fallback only for cyclic/rootless data.frame components
    if (!all(visited_tip)) {
        for (i in which(!visited_tip)) {
            st <- sites_ref
            path <- integer(0)
            k <- row_of_node[i]
            repeat {
                path <- c(path, k)
                pk <- parent_row[k]
                if (is.na(pk) || pk == k || length(path) > n_rows + 1L) break
                k <- pk
            }
            for (ri in rev(path)) {
                if (node_counts[ri] > 0L) {
                    idx_rng <- node_start[ri]:node_end[ri]
                    st[csr_site[idx_rng]] <- csr_alt[idx_rng]
                }
            }
            tip_state_mat[, i] <- st
        }
    }

    tibble::tibble(
        label = rep(tip_labels, each = n_sites),
        gene = rep.int(sites_gene, n_tips),
        position = rep.int(sites_pos, n_tips),
        reference = rep.int(sites_ref, n_tips),
        state = as.vector(tip_state_mat)
    )
}
