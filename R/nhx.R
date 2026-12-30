.strip_nhx_outer_spaces <- function(x) {
    gsub("('[^']*'|\"[^\"]*\"|\\[&&NHX[^\\]]*\\])|\\s+", "\\1", x, perl = TRUE)
}

##' read nhx tree file
##'
##'
##' @title read.nhx
##' @param file nhx file
##' @return nhx object
##' @import tidytree
##' @importFrom tibble as_tibble
##' @export
##' @examples
##' nhxfile <- system.file("extdata/NHX", "ADH.nhx", package="treeio")
##' read.nhx(nhxfile)
##' @author Guangchuang Yu \url{https://guangchuangyu.github.io}
read.nhx <- function(file) {
    treetext <- readLines(file, warn = FALSE)
    treetext <- treetext[nzchar(trimws(treetext))]
    if (length(treetext) == 0L) {
        stop("cannot find a Newick tree in the input NHX file.")
    }

    if (length(treetext) > 1L) {
        treetext <- paste0(treetext, collapse = "")
    }
    treetext <- .strip_nhx_outer_spaces(treetext)
    ## Move :branch_length[&&NHX:...] -> [&&NHX:...]:branch_length for any label & signed sci length
    pattern <- "(:[+-]?(?:\\d+\\.?\\d*|\\.\\d+)(?:[Ee][+-]?\\d+)?)(\\[&&NHX[^\\]]*\\])"
    treetext <- gsub(pattern, "\\2\\1", treetext, perl = TRUE)

    phylo <- read.nhx.tree(treetext)
    stats <- read.nhx.stats(treetext = treetext, phylo = phylo)

    new("treedata",
        file = filename(file),
        phylo = phylo,
        data = as_tibble(stats)
        )
}

read.nhx.tree <- function(treetext) {
    clean_text <- gsub("('[^']*'|\"[^\"]*\")|\\[&&NHX[^\\]]*\\]", "\\1", treetext, perl = TRUE)
    phylo <- ape::read.tree(text = find_newick(clean_text, hint = "Expected a valid Newick tree in NHX input."))
    remove_quote_in_tree_label(phylo)
}

read.nhx.stats <- function(treetext, phylo) {
    ntip <- Ntip(phylo)
    nnode <- Nnode(phylo)
    tree2 <- add_pseudo_label(phylo)
    nn <- strsplit(tree2, split = "[,\\)]", perl = TRUE)[[1L]]
    nn <- gsub("^\\(+", "", nn, perl = TRUE)
    nn <- sub("[:;].*$", "", nn, perl = TRUE)
    nn <- gsub("[ '\"]", "", nn, perl = TRUE)

    tree_label <- c(paste0("T", seq_len(ntip)), paste0("N", seq_len(nnode)))
    node <- as.character(match(nn, tree_label))

    ## Split treetext only on structural `,` and `)` outside quotes and `[...]`
    stats <- strsplit(
        treetext,
        "(?:'[^']*'|\"[^\"]*\"|\\[[^\\]]*\\])(*SKIP)(*F)|[,\\)]",
        perl = TRUE
    )[[1L]]
    if (length(stats) != length(node)) {
        stop("NHX token count (", length(stats), ") does not match tree node count (", length(node), ").")
    }
    names(stats) <- node

    has_nhx <- grep("\\[&&NHX", stats, perl = TRUE)
    if (length(has_nhx) == 0L) {
        return(tibble::tibble(node = integer(0)))
    }
    stats <- stats[has_nhx]
    stats <- sub("^.*?\\[&&NHX:?", "", stats, perl = TRUE)
    stats <- sub("\\][^\\]]*$", "", stats, perl = TRUE)
    stats <- gsub("\"", "", stats, fixed = TRUE)
    extract_nhx_feature(stats = stats)
}

extract_nhx_feature <- function(stats) {
    if (length(stats) == 0L) {
        return(tibble::tibble(node = integer(0)))
    }
    stats2 <- get_nhx_feature(nhx_features = stats)
    stats2 <- convert_to_numeric(dat = stats2)
    stats2$node <- as.integer(names(stats))
    as_tibble(stats2)
}

#' @importFrom ape Ntip Nnode
add_pseudo_label <- function(phylo) {
    phylo$tip.label <- paste0("T", seq_len(Ntip(phylo)))
    phylo$node.label <- paste0("N", seq_len(Nnode(phylo)))
    ape::write.tree(phylo)
}

get_nhx_feature <- function(nhx_features) {
    n_obs <- length(nhx_features)
    if (n_obs == 0L) {
        return(data.frame(stringsAsFactors = FALSE))
    }
    parts <- strsplit(nhx_features, split = ":", fixed = TRUE)
    lens <- lengths(parts)
    flat <- unlist(parts, use.names = FALSE)
    if (length(flat) == 0L) {
        return(as.data.frame(matrix(nrow = n_obs, ncol = 0L), stringsAsFactors = FALSE))
    }
    row_idx <- rep.int(seq_len(n_obs), lens)
    has_eq <- grepl("=", flat, fixed = TRUE)
    flat <- flat[has_eq]
    row_idx <- row_idx[has_eq]
    if (length(flat) == 0L) {
        return(as.data.frame(matrix(nrow = n_obs, ncol = 0L), stringsAsFactors = FALSE))
    }

    keys <- sub("=.*$", "", flat, perl = TRUE)
    vals <- sub("^[^=]*=", "", flat, perl = TRUE)
    keep <- nzchar(keys)
    keys <- keys[keep]
    vals <- vals[keep]
    row_idx <- row_idx[keep]

    nameSET <- sort(unique(keys))
    col_idx <- match(keys, nameSET)
    mat <- matrix(NA_character_, nrow = n_obs, ncol = length(nameSET),
                  dimnames = list(NULL, nameSET))
    mat[cbind(row_idx, col_idx)] <- vals
    as.data.frame(mat, stringsAsFactors = FALSE, check.names = FALSE)
}

get_nhx_feature_internal <- function(feature, nameSET) {
    x <- unlist(strsplit(feature, ":", fixed = TRUE), use.names = FALSE)
    x <- x[grepl("=", x, fixed = TRUE)]
    name <- sub("=.*$", "", x, perl = TRUE)
    val <- sub("^[^=]*=", "", x, perl = TRUE)
    y <- rep.int(NA_character_, length(nameSET))
    names(y) <- nameSET
    hit <- match(nameSET, name)
    ok <- !is.na(hit)
    y[ok] <- val[hit[ok]]
    y
}

convert_to_numeric <- function(dat) {
    if (ncol(dat) == 0L || nrow(dat) == 0L) {
        return(dat)
    }
    for (i in seq_len(ncol(dat))) {
        col_i <- dat[[i]]
        x <- col_i[!is.na(col_i)]
        if (length(x) > 0L && is_numeric(x)) {
            dat[[i]] <- as.numeric(col_i)
        }
    }
    dat
}
