#' Read a tree table
#'
#' Reads a delimited text table in which each row holds a single Newick tree,
#' an identifier column and any number of tree-level metadata columns. The
#' table can be a generic tree table or an AIRR-style Clone/Lineage Tree
#' table (e.g. columns \code{tree_id}, \code{clone_id}, \code{newick}, and
#' \code{nodes}).
#'
#' Each row is parsed with \code{ape::read.tree()} and returned as a
#' \code{treedata} object inside a named list of class \code{"treedataList"}
#' (the same shape returned by \code{read.beast()} for a file with multiple
#' trees). The identifier of a row is used as the name of its element
#' (duplicated identifiers are made unique by \code{make.unique()}), and all
#' columns except the Newick column, including the identifier column, are
#' stored in \code{@info$metadata} as a named list. The complete original
#' table is attached to the result as \code{attr(x, "tree_table")}.
#'
#' A table with a single row still returns a \code{treedataList} of length
#' one, so that the tabular semantics are the same for one or many trees. Use
#' \code{x[[1]]} to get the \code{treedata} object of a single-row table.
#'
#' @title Read a tree table
#' @param file path to a delimited tree table or a connection.
#' @param tree name of the Newick column. When \code{NULL}, the first
#'   existing column among \code{"newick"}, \code{"tree"} and \code{"treetext"}
#'   is used.
#' @param id name of the tree identifier column. When \code{NULL}, the first
#'   existing column among \code{"tree_id"}, \code{"clone_id"}, \code{"id"}
#'   and \code{"name"} is used; if none exists, the row numbers are used as
#'   identifiers.
#' @param sep field separator (default: tab).
#' @param ... additional arguments passed to \code{utils::read.delim()}.
#' @return a named list of \code{treedata} objects with class
#'   \code{"treedataList"} and the original table in
#'   \code{attr(x, "tree_table")}.
#' @export
#' @examples
#' tsv <- tempfile(fileext = ".tsv")
#' writeLines(c(
#'     "tree_id\tclone_id\tnewick\tmethod",
#'     "T1\tC1\t((a:1,b:1):1,c:1);\tNJ",
#'     "T2\tC2\t(a:2,b:2);\tML"
#' ), tsv)
#' trees <- read.treetable(tsv)
#' trees
#' trees[[1]]@info$metadata
#' attr(trees, "tree_table")
#'
#' out <- tempfile(fileext = ".tsv")
#' write.treetable(trees, out)
#' read.treetable(out)
read.treetable <- function(file, tree = NULL, id = NULL, sep = "\t", ...) {
    if (missing(file)) {
        stop("`file` should be a path to a tree table or a connection",
             call. = FALSE)
    }
    if (!(inherits(file, "connection") ||
          (is.character(file) && length(file) == 1L))) {
        stop("`file` should be a path to a tree table or a connection",
             call. = FALSE)
    }
    if (is.character(file)) {
        if (!nzchar(file)) {
            stop("`file` should be a path to a tree table or a connection",
                 call. = FALSE)
        }
        if (!file.exists(file)) {
            stop("tree table file does not exist: ", file, call. = FALSE)
        }
    }

    dots <- list(...)
    ## standard CSV-style quoting is used for non-tab separators so that a
    ## Newick string with the separator (e.g. a comma) is not split
    quote_default <- if (identical(sep, "\t")) "" else "\""
    args <- list(file = file,
                 header = TRUE,
                 sep = sep,
                 quote = quote_default,
                 comment.char = "",
                 check.names = FALSE,
                 stringsAsFactors = FALSE)
    if (length(dots)) {
        nms <- names(dots)
        for (nm in nms[nzchar(nms)]) {
            args[[nm]] <- dots[[nm]]
        }
    }
    df <- tryCatch(do.call(utils::read.delim, args),
                   error = function(e) {
                       stop("failed to read the tree table: ",
                            conditionMessage(e), call. = FALSE)
                   })
    if (!is.data.frame(df)) {
        stop("the tree table could not be read as a data frame",
             call. = FALSE)
    }
    if (nrow(df) == 0L) {
        stop("the tree table contains no trees (no rows)", call. = FALSE)
    }
    if (ncol(df) == 0L) {
        stop("the tree table contains no columns", call. = FALSE)
    }

    cols <- colnames(df)
    if (!is.null(tree)) {
        if (!is.character(tree) || length(tree) != 1L || !nzchar(tree)) {
            stop("`tree` should be a single column name", call. = FALSE)
        }
        if (!tree %in% cols) {
            stop("Newick column '", tree, "' not found in the tree table; ",
                 "available columns: ", paste(cols, collapse = ", "),
                 call. = FALSE)
        }
        tree_col <- tree
    } else {
        candidates <- c("newick", "tree", "treetext")
        hit <- candidates[candidates %in% cols]
        if (!length(hit)) {
            stop("cannot find a Newick tree column in the tree table; ",
                 "expected one of 'newick', 'tree' or 'treetext' ",
                 "(or set `tree`). Available columns: ",
                 paste(cols, collapse = ", "),
                 call. = FALSE)
        }
        tree_col <- hit[1L]
    }
    tree_idx <- match(tree_col, cols)

    if (!is.null(id)) {
        if (!is.character(id) || length(id) != 1L || !nzchar(id)) {
            stop("`id` should be a single column name", call. = FALSE)
        }
        if (!id %in% cols) {
            stop("identifier column '", id, "' not found in the tree table; ",
                 "available columns: ", paste(cols, collapse = ", "),
                 call. = FALSE)
        }
        ids <- as.character(df[[id]])
    } else {
        id_candidates <- c("tree_id", "clone_id", "id", "name")
        hit <- id_candidates[id_candidates %in% cols]
        if (length(hit)) {
            ids <- as.character(df[[hit[1L]]])
        } else {
            ids <- as.character(seq_len(nrow(df)))
        }
    }
    missing_id <- is.na(ids) | !nzchar(trimws(ids))
    if (any(missing_id)) {
        ids[missing_id] <- as.character(which(missing_id))
    }

    meta_idx <- setdiff(seq_len(ncol(df)), tree_idx)
    meta_names <- cols[meta_idx]
    trees <- vector("list", nrow(df))
    for (i in seq_len(nrow(df))) {
        label_id <- ids[i]
        nwk <- df[[tree_col]][i]
        if (length(nwk) != 1L || is.na(nwk) ||
            !nzchar(trimws(as.character(nwk)))) {
            stop(sprintf("failed to parse Newick tree at row %d (id '%s'): the Newick string is missing",
                         i, label_id), call. = FALSE)
        }
        nwk <- as.character(nwk)
        txt <- trimws(nwk)
        if (!grepl("^\\(", txt) || !grepl(";$", txt)) {
            stop(sprintf("failed to parse Newick tree at row %d (id '%s'): the text is not a Newick tree",
                         i, label_id), call. = FALSE)
        }
        phy <- tryCatch(suppressWarnings(ape::read.tree(text = txt)),
                        error = function(e) {
                            stop(sprintf("failed to parse Newick tree at row %d (id '%s'): %s",
                                         i, label_id, conditionMessage(e)),
                                 call. = FALSE)
                        })
        if (is.null(phy) || length(phy) == 0L) {
            stop(sprintf("failed to parse Newick tree at row %d (id '%s'): the Newick string is not a valid tree",
                         i, label_id), call. = FALSE)
        }
        if (inherits(phy, "multiPhylo")) {
            if (length(phy) > 1L) {
                stop(sprintf("row %d (id '%s') contains %d Newick trees; each row must contain a single tree",
                             i, label_id, length(phy)), call. = FALSE)
            }
            phy <- phy[[1L]]
        }
        if (!inherits(phy, "phylo")) {
            stop(sprintf("failed to parse Newick tree at row %d (id '%s'): the result is not a phylo object",
                         i, label_id), call. = FALSE)
        }

        md <- as.list(df[i, meta_idx, drop = FALSE])
        names(md) <- meta_names
        obj <- new("treedata", phylo = phy)
        obj@info$metadata <- md
        trees[[i]] <- obj
    }
    names(trees) <- make.unique(ids)
    class(trees) <- "treedataList"
    attr(trees, "tree_table") <- df
    trees
}

#' Write a tree table
#'
#' Writes a \code{phylo} or \code{treedata} object, or a list of them, as a
#' delimited tree table with one Newick tree per row. The first column is
#' \code{tree_id}, taken from the names of \code{x} (or from
#' \code{seq_along(x)} when \code{x} has no names). Metadata columns are
#' collected from \code{@info$metadata} of the trees in order of first
#' appearance; a tree that lacks a column gets \code{NA}. The last column is
#' \code{newick}, generated with \code{ape::write.tree()}. A metadata column
#' named \code{tree_id} or \code{newick} is not written again because those
#' names are reserved for the identifier and tree columns.
#'
#' The output can be read back with \code{read.treetable()}, including the
#' tree-level metadata.
#'
#' @title Write a tree table
#' @param x a \code{phylo} or \code{treedata} object, or a named or unnamed
#'   list of such objects.
#' @param file output file path. The default \code{""} writes to the console.
#' @param sep field separator (default: tab).
#' @param ... additional arguments passed to \code{utils::write.table()},
#'   e.g. \code{quote} or \code{na}.
#' @return invisibly the \code{file} argument.
#' @export
#' @examples
#' tr <- ape::read.tree(text = "(a:1,b:2);")
#' write.treetable(list(T1 = tr), file = "")
#'
#' tsv <- tempfile(fileext = ".tsv")
#' write.treetable(list(T1 = tr), tsv)
#' read.treetable(tsv)
write.treetable <- function(x, file = "", sep = "\t", ...) {
    trees <- x
    if (inherits(x, "treedata") || inherits(x, "phylo")) {
        trees <- list(x)
    }
    if (!is.list(trees) || is.data.frame(trees)) {
        stop("`x` should be a phylo or treedata object, or a list of them",
             call. = FALSE)
    }
    if (length(trees) == 0L) {
        stop("`x` contains no trees to write", call. = FALSE)
    }

    ids <- names(trees)
    if (is.null(ids)) {
        ids <- as.character(seq_along(trees))
    } else {
        ids <- as.character(ids)
        missing_id <- is.na(ids) | !nzchar(ids)
        if (any(missing_id)) {
            ids[missing_id] <- as.character(which(missing_id))
        }
    }

    phylos <- vector("list", length(trees))
    metas <- vector("list", length(trees))
    for (i in seq_along(trees)) {
        ti <- trees[[i]]
        if (inherits(ti, "treedata")) {
            phy <- ti@phylo
            md <- ti@info$metadata
        } else if (inherits(ti, "phylo")) {
            phy <- ti
            md <- NULL
        } else {
            stop(sprintf("element %d of `x` is not a phylo or treedata object",
                         i), call. = FALSE)
        }
        if (inherits(phy, "multiPhylo")) {
            stop(sprintf("element %d of `x` contains more than one tree", i),
                 call. = FALSE)
        }
        if (!inherits(phy, "phylo")) {
            stop(sprintf("element %d of `x` does not contain a phylo object",
                         i), call. = FALSE)
        }
        if (!is.null(md) && is.data.frame(md)) {
            md <- as.list(md)
        }
        if (!is.null(md) && !is.list(md)) {
            stop(sprintf("the metadata of element %d of `x` should be a list",
                         i), call. = FALSE)
        }
        phylos[[i]] <- phy
        metas[[i]] <- md
    }

    newicks <- vapply(phylos, function(p) {
        paste(ape::write.tree(p), collapse = "")
    }, character(1))

    meta_cols <- character()
    for (md in metas) {
        if (length(md)) {
            nms <- names(md)
            if (!is.null(nms)) {
                meta_cols <- c(meta_cols, setdiff(nms, meta_cols))
            }
        }
    }
    meta_cols <- setdiff(meta_cols, c("tree_id", "newick"))

    out <- data.frame(tree_id = ids, check.names = FALSE,
                      stringsAsFactors = FALSE)
    for (col in meta_cols) {
        vals <- lapply(metas, function(md, col) {
            if (length(md) && col %in% names(md)) md[[col]] else NA
        }, col = col)
        vals <- lapply(vals, function(v) {
            if (length(v) == 0L) return(NA)
            if (is.factor(v)) return(as.character(v))
            if (length(v) == 1L) {
                if (is.atomic(v)) return(v)
                return(as.character(v[[1L]]))
            }
            paste(v, collapse = ";")
        })
        out[[col]] <- unlist(vals, use.names = FALSE)
    }
    out$newick <- newicks

    dots <- list(...)
    ## do not quote TSV fields (the Newick string stays bare and readable);
    ## quote fields for separators that may occur in a Newick string
    quote <- if (identical(sep, "\t")) FALSE else TRUE
    args <- list(x = out,
                 file = file,
                 sep = sep,
                 row.names = FALSE,
                 quote = quote)
    if (length(dots)) {
        nms <- names(dots)
        for (nm in nms[nzchar(nms)]) {
            args[[nm]] <- dots[[nm]]
        }
    }
    tryCatch(do.call(utils::write.table, args),
             error = function(e) {
                 stop("failed to write the tree table: ",
                      conditionMessage(e), call. = FALSE)
             })
    invisible(file)
}
