## Extended Newick (eNewick) input/output for explicit tidynetwork objects.
##
## The eNewick format (Cardona et al. 2008) represents a reticulation by
## writing the hybrid node twice: once as a labelled clade
##   (child1, child2, ...)  #H<id> : <branch length>
## which defines the hybrid node and its major (backbone) parent edge, and
## once as a leaf reference
##   #H<id> : <branch length>
## placed under the minor (reticulation) parent.
##
## We extend the format with a Newick edge annotation to carry heritage
## probabilities (gamma), written on the branch of each hybrid incoming edge:
##   <...>#H9:<length>[&gamma=<0..1>]     (major edge)
##   #H9:<length>[&gamma=<0..1>]         (minor edge)
## Both read_enewick() and write_enewick() use the same convention, so a
## network with gamma values round-trips. When no annotation is present gamma
## is NA (which tidynetwork permits). Other [&key=value] annotations are
## ignored on input and not emitted on output.

#' Read an extended Newick (eNewick) network
#'
#' Parses standard extended Newick, i.e. Newick with hybrid (reticulation)
#' nodes written as a repeated `#H` label. Branch lengths and optional
#' `[&gamma=...]` edge annotations are preserved. A plain Newick tree with no
#' hybrid label is read as a network with zero hybrid nodes.
#'
#' @details
#' The hybrid label (e.g. `#H9`) must appear first on a clade
#' (`(... , ...)#H9:<length>`) and then once per minor parent as a leaf
#' (`#H9:<length>`); this matches the output of `ape::write.evonet`.
#' A minor-parent leaf is interpreted as a reticulation edge from its parent
#' to the hybrid node; its branch length is stored as the length of that edge
#' (note that `ape::write.evonet` instead writes a cumulative distance there,
#' so a string produced by ape will carry that value on the reticulation edge).
#'
#' Gamma convention: an edge annotation of the form `[&gamma=x]` immediately
#' following a branch length is stored in the `gamma` column of that edge.
#' Hybrid nodes require gamma on all their incoming edges summing to 1; a
#' partially annotated hybrid is rejected by `tidynetwork` validation.
#'
#' @param file path to a file containing an eNewick string; used when `text`
#'   is `NULL`.
#' @param text an eNewick string. When supplied, `file` is ignored.
#' @param ... currently ignored; kept for consistency with other readers.
#' @return a `tidytree::tidynetwork` of type `"explicit"`, rooted and directed.
#' @export
#' @examples
#' txt <- "(((t2:0.57,t6:0.10)#H9:0.68,t5:0.90):0.45,#H9:1.13);"
#' net <- read_enewick(text = txt)
#' net
read_enewick <- function(file = "", text = NULL, ...) {
    txt <- .enewick_get_text(file, text)
    parsed <- .enewick_parse(txt)
    .enewick_build_network(parsed)
}

#' Write an extended Newick (eNewick) network
#'
#' Serializes an explicit `tidynetwork` as extended Newick. Hybrid nodes are
#' written twice, following the convention produced by `ape::write.evonet`:
#' the hybrid clade carries its label (e.g. `#H9`) on the major edge and one
#' leaf reference is emitted per minor parent. Edge lengths are preserved.
#'
#' @details
#' Gamma convention: when an incoming edge of a hybrid carries a non-missing
#' `gamma`, it is written as a Newick edge annotation `[&gamma=x]` on the
#' corresponding branch, so `read_enewick()` recovers it. The major edge is
#' chosen as the incoming edge with `edge_type == "hybrid_major"` (falling
#' back to the largest gamma, then the first edge); the remaining incoming
#' edges are written as minor references.
#'
#' @param x an explicit `tidynetwork` object.
#' @param file a file path. If `""` (default), the eNewick string is returned
#'   as a character string (like `ape::write.tree`); otherwise the string is
#'   written to `file` and returned invisibly.
#' @param ... currently ignored.
#' @return the eNewick string (invisibly when written to a file).
#' @export
#' @examples
#' txt <- "(((t2:0.57,t6:0.10)#H9:0.68,t5:0.90):0.45,#H9:1.13);"
#' net <- read_enewick(text = txt)
#' write_enewick(net)
write_enewick <- function(x, file = "", ...) {
    if (!inherits(x, "tidynetwork"))
        stop("`x` must be a tidynetwork object", call. = FALSE)
    if (!identical(x$type, "explicit"))
        stop("write_enewick() requires an explicit tidynetwork; ",
             "split networks are not supported", call. = FALSE)

    txt <- .enewick_serialize(x)
    if (!is.null(file) && !identical(file, "")) {
        writeLines(txt, file)
        return(invisible(txt))
    }
    txt
}

## ---------------------------------------------------------------------------
## input helpers
## ---------------------------------------------------------------------------

.enewick_get_text <- function(file, text) {
    if (!is.null(text)) {
        if (length(text) != 1L || is.na(text))
            stop("`text` must be a single non-missing string", call. = FALSE)
        return(as.character(text))
    }
    if (is.null(file) || length(file) != 1L || is.na(file) ||
        identical(file, ""))
        stop("provide either `text` or a `file`", call. = FALSE)
    if (!file.exists(file))
        stop("file not found: ", file, call. = FALSE)
    lines <- readLines(file, warn = FALSE)
    lines <- lines[nzchar(trimws(lines))]
    if (!length(lines))
        stop("file is empty: ", file, call. = FALSE)
    paste(lines, collapse = "")
}

.enewick_parse <- function(txt) {
    chars <- strsplit(txt, "")[[1L]]
    st <- new.env(parent = emptyenv())
    st$chars <- chars
    st$i <- 1L
    st$n <- length(chars)
    st$next_node <- 0L
    st$nodes <- list()
    st$edges <- list()
    st$hybrids <- list()   # label (with '#') -> node id
    st$refs <- list()      # pending minor edges

    .ew_skip_ws(st)
    root <- .ew_parse_subtree(st, parent = NA_integer_)
    .ew_skip_ws(st)
    if (!.ew_eof(st) && .ew_peek(st) == ";")
        st$i <- st$i + 1L
    .ew_skip_ws(st)
    if (!.ew_eof(st))
        stop("eNewick: unexpected trailing content after the tree",
             call. = FALSE)

    ## resolve hybrid references now that all definitions are known
    for (ref in st$refs) {
        hid <- st$hybrids[[ref$label]]
        if (is.null(hid)) {
            ## hybrid tip: both occurrences are leaves, the first one
            ## defines the hybrid node and the remaining ones are minor
            ## parent references
            node_label <- if (!is.na(ref$ann_label)) ref$ann_label
                          else ref$label
            hid <- .ew_new_node(st, node_label)
            st$hybrids[[ref$label]] <- hid
            st$edges[[length(st$edges) + 1L]] <- list(
                from = ref$from, to = hid, length = ref$length,
                gamma = ref$gamma, edge_type = "hybrid_major")
            next
        }
        st$edges[[length(st$edges) + 1L]] <- list(
            from = ref$from, to = hid, length = ref$length,
            gamma = ref$gamma, edge_type = "hybrid_minor")
    }

    if (length(st$nodes) < 1L)
        stop("eNewick: no nodes parsed", call. = FALSE)

    list(nodes = st$nodes, edges = st$edges, root = root)
}

.ew_eof <- function(st) st$i > st$n

.ew_peek <- function(st) {
    if (.ew_eof(st)) return("")
    st$chars[st$i]
}

.ew_skip_ws <- function(st) {
    while (!.ew_eof(st) && grepl("[ \t\r\n]", .ew_peek(st)))
        st$i <- st$i + 1L
    invisible(NULL)
}

.ew_new_node <- function(st, label) {
    id <- st$next_node + 1L
    st$next_node <- id
    st$nodes[[id]] <- list(id = id, label = label)
    id
}

.ew_add_edge <- function(st, from, to, length, gamma, edge_type) {
    if (is.na(from)) return(invisible(NULL))
    st$edges[[length(st$edges) + 1L]] <- list(
        from = as.integer(from), to = as.integer(to),
        length = length, gamma = gamma, edge_type = edge_type)
    invisible(NULL)
}

## read a (possibly quoted) label; returns NA_character_ when none is present
.ew_try_label <- function(st) {
    .ew_skip_ws(st)
    if (.ew_eof(st)) return(NA_character_)
    ch <- .ew_peek(st)
    if (ch %in% c("(", ")", ",", ":", ";", "[", "]"))
        return(NA_character_)
    if (ch == "'") {
        st$i <- st$i + 1L
        out <- character(0)
        while (!.ew_eof(st)) {
            c <- .ew_peek(st)
            if (c == "'") {
                if (st$i < st$n && st$chars[st$i + 1L] == "'") {
                    out <- c(out, "'"); st$i <- st$i + 2L; next
                }
                st$i <- st$i + 1L
                break
            }
            out <- c(out, c)
            st$i <- st$i + 1L
        }
        return(paste(out, collapse = ""))
    }
    out <- character(0)
    while (!.ew_eof(st)) {
        c <- .ew_peek(st)
        if (c %in% c("(", ")", ",", ":", ";", "[", "]", " ",
                     "\t", "\r", "\n"))
            break
        out <- c(out, c)
        st$i <- st$i + 1L
    }
    if (!length(out)) return(NA_character_)
    paste(out, collapse = "")
}

.ew_try_length <- function(st) {
    .ew_skip_ws(st)
    if (.ew_eof(st) || .ew_peek(st) != ":")
        return(NA_real_)
    st$i <- st$i + 1L
    .ew_skip_ws(st)
    out <- character(0)
    while (!.ew_eof(st) && grepl("[0-9eE.+-]", .ew_peek(st))) {
        out <- c(out, .ew_peek(st))
        st$i <- st$i + 1L
    }
    if (!length(out))
        stop("eNewick: missing branch length after ':'", call. = FALSE)
    val <- suppressWarnings(as.numeric(paste(out, collapse = "")))
    if (is.na(val))
        stop("eNewick: invalid branch length '", paste(out, collapse = ""),
             "'", call. = FALSE)
    val
}

## consume any [&key=value] blocks, returning gamma and label annotations
## (gamma is the heritage probability, label restores a renamed hybrid label)
.ew_try_annot <- function(st) {
    gamma <- NA_real_
    label <- NA_character_
    repeat {
        .ew_skip_ws(st)
        if (.ew_eof(st) || .ew_peek(st) != "[")
            break
        st$i <- st$i + 1L
        out <- character(0)
        while (!.ew_eof(st) && .ew_peek(st) != "]") {
            out <- c(out, .ew_peek(st))
            st$i <- st$i + 1L
        }
        if (.ew_eof(st))
            stop("eNewick: unclosed annotation '['", call. = FALSE)
        st$i <- st$i + 1L   # consume ']'
        content <- paste(out, collapse = "")
        m <- regmatches(content,
                        regexec("(^|[&,])\\s*gamma\\s*=\\s*([-+0-9.eE]+)",
                                content, perl = TRUE))[[1L]]
        if (length(m) > 2L) {
            g <- suppressWarnings(as.numeric(m[3L]))
            if (!is.na(g)) gamma <- g
        }
        m <- regmatches(content,
                        regexec("(^|[&,])\\s*label\\s*=\\s*([^,&\\]]+)",
                                content, perl = TRUE))[[1L]]
        if (length(m) > 2L) label <- m[3L]
    }
    list(gamma = gamma, label = label)
}

## parse a subtree and return its node id (or NULL for a hybrid reference leaf)
.ew_parse_subtree <- function(st, parent) {
    .ew_skip_ws(st)
    if (.ew_eof(st))
        stop("eNewick: unexpected end of string", call. = FALSE)

    if (.ew_peek(st) == "(") {
        st$i <- st$i + 1L
        id <- .ew_new_node(st, NA_character_)
        kids <- list()
        repeat {
            .ew_skip_ws(st)
            child <- .ew_parse_subtree(st, parent = id)
            if (!is.null(child)) kids[[length(kids) + 1L]] <- child
            .ew_skip_ws(st)
            if (.ew_eof(st))
                stop("eNewick: unbalanced parentheses", call. = FALSE)
            sep <- .ew_peek(st)
            if (sep == ",") { st$i <- st$i + 1L; next }
            if (sep == ")") { st$i <- st$i + 1L; break }
            stop("eNewick: expected ',' or ')' but found '", sep, "'",
                 call. = FALSE)
        }
        ## label / length / annotations after the clade
        label <- .ew_try_label(st)
        length <- NA_real_
        gamma <- NA_real_
        ann_label <- NA_character_
        repeat {
            .ew_skip_ws(st)
            if (.ew_eof(st)) break
            ch <- .ew_peek(st)
            if (ch == ":") {
                if (!is.na(length))
                    stop("eNewick: duplicate branch length", call. = FALSE)
                length <- .ew_try_length(st)
            } else if (ch == "[") {
                a <- .ew_try_annot(st)
                if (!is.na(a$gamma)) gamma <- a$gamma
                if (!is.na(a$label)) ann_label <- a$label
            } else break
        }
        is_hybrid <- !is.na(label) && startsWith(label, "#")
        st$nodes[[id]]$label <- if (!is.na(ann_label)) ann_label
                                  else if (is.na(label)) NA_character_
                                  else label
        if (is_hybrid)
            st$hybrids[[label]] <- id
        .ew_add_edge(st, parent, id, length, gamma,
                     if (is_hybrid) "hybrid_major" else "tree")
        return(id)
    }

    ## leaf (or hybrid reference)
    label <- .ew_try_label(st)
    if (is.na(label))
        stop("eNewick: missing label for a node", call. = FALSE)
    length <- NA_real_
    gamma <- NA_real_
    ann_label <- NA_character_
    repeat {
        .ew_skip_ws(st)
        if (.ew_eof(st)) break
        ch <- .ew_peek(st)
        if (ch == ":") {
            if (!is.na(length))
                stop("eNewick: duplicate branch length", call. = FALSE)
            length <- .ew_try_length(st)
        } else if (ch == "[") {
            a <- .ew_try_annot(st)
            if (!is.na(a$gamma)) gamma <- a$gamma
            if (!is.na(a$label)) ann_label <- a$label
        } else break
    }

    if (startsWith(label, "#")) {
        if (!is.na(parent))
            st$refs[[length(st$refs) + 1L]] <- list(
                label = label, from = parent,
                length = length, gamma = gamma,
                ann_label = ann_label)
        return(NULL)
    }

    id <- .ew_new_node(st, label)
    .ew_add_edge(st, parent, id, length, gamma, "tree")
    id
}

.enewick_build_network <- function(parsed) {
    nodes <- parsed$nodes
    edges <- parsed$edges
    node_df <- tibble::tibble(
        node = vapply(nodes, `[[`, integer(1L), "id"),
        label = vapply(nodes, function(z)
            if (is.null(z$label) || is.na(z$label)) NA_character_
            else as.character(z$label), character(1L))
    )
    if (!length(edges)) {
        edge_df <- tibble::tibble(
            from = integer(0), to = integer(0), length = numeric(0),
            gamma = numeric(0), edge_type = character(0))
    } else {
        edge_df <- tibble::tibble(
            from = vapply(edges, `[[`, integer(1L), "from"),
            to = vapply(edges, `[[`, integer(1L), "to"),
            length = vapply(edges, function(z)
                if (is.null(z$length) || is.na(z$length)) NA_real_
                else as.numeric(z$length), numeric(1L)),
            gamma = vapply(edges, function(z)
                if (is.null(z$gamma) || is.na(z$gamma)) NA_real_
                else as.numeric(z$gamma), numeric(1L)),
            edge_type = vapply(edges, function(z) z$edge_type,
                               character(1L))
        )
    }
    tidytree::tidynetwork(node_df, edge_df, type = "explicit",
                           rooted = TRUE, directed = TRUE)
}

## ---------------------------------------------------------------------------
## output helpers
## ---------------------------------------------------------------------------

.enewick_serialize <- function(x) {
    nodes <- x$nodes
    edges <- x$edges
    n <- nrow(nodes)
    ids <- nodes$node
    lab <- nodes$label

    ## incoming edges per node
    incoming <- split(seq_len(nrow(edges)), edges$to)
    ## outgoing edges per node
    outgoing <- split(seq_len(nrow(edges)), edges$from)

    is_hybrid <- vapply(ids, function(v) length(incoming[[as.character(v)]]) > 1L,
                        logical(1L))
    ## fall back to the explicit flag if in-degree logic found nothing
    if (!any(is_hybrid) && any(nodes$is_hybrid))
        is_hybrid <- as.logical(nodes$is_hybrid)

    ## hybrid label used consistently for definition and references
    hlab <- stats::setNames(character(n), as.character(ids))
    ## original label for hybrids whose label is not a valid eNewick
    ## hybrid identifier (it does not start with '#')
    hann <- stats::setNames(rep(NA_character_, n), as.character(ids))
    for (i in seq_len(n)) {
        if (is_hybrid[[i]]) {
            l <- lab[[i]]
            if (!is.na(l) && nzchar(l) && startsWith(l, "#")) {
                hlab[[as.character(ids[[i]])]] <- l
            } else {
                hlab[[as.character(ids[[i]])]] <- paste0("#H", ids[[i]])
                if (!is.na(l) && nzchar(l)) {
                    if (grepl("[,\\]&]", l)) {
                        stop("write_enewick(): cannot represent hybrid label '",
                             l, "' in an eNewick annotation", call. = FALSE)
                    }
                    hann[[as.character(ids[[i]])]] <- l
                }
            }
        }
    }

    .ew_number <- function(val) {
        if (length(val) != 1L || is.na(val)) return("")
        sprintf("%.15g", as.numeric(val))
    }

    .ew_edge_suffix <- function(eidx) {
        if (length(eidx) != 1L || is.na(eidx)) return("")
        e <- edges[eidx, , drop = FALSE]
        s <- .ew_number(e$length)
        if (nzchar(s)) s <- paste0(":", s)
        if (!is.na(e$gamma))
            s <- paste0(s, "[&gamma=", .ew_number(e$gamma), "]")
        s
    }

    .ew_quote <- function(label) {
        if (length(label) != 1L || is.na(label) || !nzchar(label))
            return("")
        if (grepl("[^A-Za-z0-9_.-]", label)) {
            paste0("'", gsub("'", "''", label, fixed = TRUE), "'")
        } else {
            label
        }
    }

    .ew_hybrid_label <- function(i) {
        id <- as.character(ids[[i]])
        s <- hlab[[id]]
        if (!is.na(hann[[id]]))
            s <- paste0(s, "[&label=", hann[[id]], "]")
        s
    }

    .ew_node_label <- function(i) {
        if (is_hybrid[[i]]) {
            .ew_hybrid_label(i)
        } else if (!is.na(lab[[i]]) && nzchar(lab[[i]])) {
            .ew_quote(lab[[i]])
        } else {
            ""
        }
    }

    ## choose the major incoming edge for each hybrid node
    major_edge <- stats::setNames(rep(NA_integer_, n), as.character(ids))
    for (i in seq_len(n)) {
        if (!is_hybrid[[i]]) next
        ie <- incoming[[as.character(ids[[i]])]]
        maj <- ie[edges$edge_type[ie] == "hybrid_major"]
        if (!length(maj)) {
            g <- edges$gamma[ie]
            if (any(!is.na(g))) maj <- ie[which.max(ifelse(is.na(g), -1, g))]
        }
        if (!length(maj)) maj <- ie[1L]
        major_edge[[as.character(ids[[i]])]] <- maj
    }

    serialise_node <- function(v, incoming_edge) {
        idx <- which(ids == v)
        i <- idx[1L]
        kids <- list()
        oe <- outgoing[[as.character(v)]]
        if (length(oe)) {
            for (eidx in oe) {
                child <- edges$to[eidx]
                cidx <- which(ids == child)[1L]
                if (edges$edge_type[eidx] == "hybrid_minor") {
                    ## minor reference leaf
                    s <- paste0(.ew_node_label(cidx),
                                .ew_edge_suffix(eidx))
                    kids[[length(kids) + 1L]] <- s
                } else {
                    kids[[length(kids) + 1L]] <- serialise_node(
                        child, eidx)
                }
            }
        }

        suffix <- .ew_edge_suffix(incoming_edge)
        if (length(kids)) {
            body <- paste0("(", paste(unlist(kids), collapse = ","), ")")
            body <- paste0(body, .ew_node_label(i))
            return(paste0(body, suffix))
        }
        ## leaf
        label <- if (is_hybrid[[i]]) {
            .ew_hybrid_label(i)
        } else if (!is.na(lab[[i]]) && nzchar(lab[[i]])) {
            .ew_quote(lab[[i]])
        } else {
            as.character(v)
        }
        paste0(label, suffix)
    }

    roots <- ids[vapply(ids, function(v)
        length(incoming[[as.character(v)]]) == 0L, logical(1L))]
    if (length(roots) != 1L)
        stop("write_enewick(): expected exactly one root node, found ",
             length(roots), call. = FALSE)

    paste0(serialise_node(roots[1L], NA_integer_), ";")
}
