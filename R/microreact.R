.microreact_id_col <- function(nms) {
    lc <- tolower(nms)
    for (cand in c("id", "label", "name")) {
        hit <- which(lc == cand)
        if (length(hit)) return(nms[hit[1]])
    }
    nms[1]
}

## mirror the label sanitising done by ape::write.tree() so the metadata IDs
## agree with the tip labels actually written to the Newick file
.microreact_clean_label <- function(x) {
    x <- gsub("^[[:space:]\\(]+", "", x)
    x <- gsub("[[:space:]\\)]+$", "", x)
    x <- gsub("[[:space:]]", "_", x)
    x <- gsub("[,:;]", "-", x)
    x <- gsub("[\\(\\)]", "-", x)
    x
}

## parse a date column without the surprising defaults of as.Date():
## numeric values are decimal years (as in Nextstrain's num_date),
## characters accept ISO dates, ISO month/year precision and m/d/Y
.microreact_as_date <- function(x) {
    if (inherits(x, "Date")) return(x)
    if (inherits(x, "POSIXt")) return(as.Date(x))
    if (is.numeric(x)) {
        out <- rep(as.Date(NA), length(x))
        keep <- !is.na(x)
        if (any(keep)) {
            if (any(x[keep] < 1000 | x[keep] > 9999)) {
                stop("date column contains values that are not 4-digit years",
                     call. = FALSE)
            }
            yr <- floor(x[keep])
            start <- as.Date(sprintf("%04d-01-01", as.integer(yr)))
            frac <- x[keep] - yr
            out[keep] <- start + as.integer(round(frac * 365.25))
        }
        return(out)
    }
    x <- as.character(x)
    out <- rep(as.Date(NA), length(x))
    todo <- !is.na(x) & nzchar(trimws(x))
    parse_one <- function(s) {
        s <- trimws(s)
        if (grepl("^\\d{4}-\\d{2}-\\d{2}$", s))
            return(as.Date(s, format = "%Y-%m-%d"))
        if (grepl("^\\d{4}/\\d{2}/\\d{2}$", s))
            return(as.Date(s, format = "%Y/%m/%d"))
        if (grepl("^\\d{4}-\\d{2}$", s))
            return(as.Date(paste0(s, "-01"), format = "%Y-%m-%d"))
        if (grepl("^\\d{4}$", s))
            return(as.Date(paste0(s, "-01-01"), format = "%Y-%m-%d"))
        if (grepl("^\\d{8}$", s))
            return(as.Date(s, format = "%Y%m%d"))
        if (grepl("^\\d{1,2}/\\d{1,2}/\\d{4}$", s))
            return(as.Date(s, format = "%m/%d/%Y"))
        if (grepl("^\\d{1,2}-\\d{1,2}-\\d{4}$", s))
            return(as.Date(s, format = "%m-%d-%Y"))
        as.Date(NA)
    }
    if (any(todo)) {
        vals <- vapply(x[todo], function(s) as.numeric(parse_one(s)),
                       numeric(1))
        out[todo] <- as.Date(vals, origin = "1970-01-01")
        if (anyNA(vals)) {
            warning(sum(is.na(vals)),
                    " date value(s) could not be parsed and are set to NA",
                    call. = FALSE)
        }
    }
    out
}

#' Write Microreact upload files
#'
#' Writes a Newick tree and a tab-separated metadata table that can be
#' uploaded together to Microreact. The metadata table always has an
#' \code{ID} column matching the tree tip labels. Latitude/longitude columns
#' are renamed to \code{Latitude}/\code{Longitude}, and a date column is
#' expanded to \code{Year}, \code{Month} and \code{Day}.
#'
#' @param x a treedata object (or a phylo object).
#' @param file output prefix. The tree is written to \code{file.nwk} and the
#'   metadata table to \code{file.tsv}.
#' @param metadata optional data frame with tip metadata. Its \code{ID},
#'   \code{label} or first column is matched to the tree tip labels. If
#'   \code{NULL}, the metadata stored in \code{x} is used.
#' @param lat,lon,date optional column names of the latitude, longitude and
#'   date columns. When \code{NULL}, columns named like \code{latitude}/\code{lat},
#'   \code{longitude}/\code{lon}/\code{long} and \code{date} are used if present.
#' @return invisibly a list with the paths of the tree and metadata files.
#' @export
#' @examples
#' tr <- read.nextstrain.json(
#'   system.file("extdata", "nextstrain.json", "minimal_v2.json", package="treeio")
#' )
#' out <- tempfile()
#' write.microreact(tr, out)
#' read.microreact(paste0(out, ".nwk"), paste0(out, ".tsv"))
write.microreact <- function(x, file, metadata = NULL, lat = NULL, lon = NULL,
                             date = NULL) {
    if (inherits(x, "phylo")) {
        x <- as.treedata(x)
    }
    if (!inherits(x, "treedata")) {
        stop("`x` should be a treedata object", call. = FALSE)
    }
    if (missing(file) || !is.character(file) || length(file) != 1 ||
        !nzchar(file)) {
        stop("`file` should be an output file prefix", call. = FALSE)
    }
    tips <- x@phylo$tip.label
    d <- as.data.frame(tidytree::as_tibble(x))
    structural <- c("node", "parent", "branch.length", "label", "isTip",
                    "x", "y", "branch", "angle", ".panel")

    if (is.null(metadata)) {
        index <- match(tips, d$label)
        src <- d[index, setdiff(colnames(d), structural), drop = FALSE]
        src <- src[, !vapply(src, is.list, logical(1)), drop = FALSE]
        src <- src[, setdiff(colnames(src), "ID"), drop = FALSE]
    } else {
        if (!is.data.frame(metadata)) {
            stop("`metadata` should be a data frame", call. = FALSE)
        }
        idcol <- .microreact_id_col(colnames(metadata))
        index <- match(tips, as.character(metadata[[idcol]]))
        src <- metadata[index, setdiff(colnames(metadata), idcol), drop = FALSE]
        src <- src[, !vapply(src, is.list, logical(1)), drop = FALSE]
        src <- src[, setdiff(colnames(src), "ID"), drop = FALSE]
    }
    if (anyNA(index)) {
        warning(sum(is.na(index)), " tip(s) have no metadata", call. = FALSE)
    }

    nms <- colnames(src)
    find_col <- function(patterns) {
        hit <- which(tolower(nms) %in% patterns)
        if (length(hit)) nms[hit[1]] else NULL
    }
    if (is.null(lat)) lat <- find_col(c("latitude", "lat"))
    if (is.null(lon)) lon <- find_col(c("longitude", "lon", "long", "lng"))
    if (is.null(date)) {
        date <- find_col(c("date", "sample_date", "collection_date",
                           "collection date"))
    }
    if (!is.null(lat) && !lat %in% nms) {
        stop("latitude column not found: ", lat, call. = FALSE)
    }
    if (!is.null(lon) && !lon %in% nms) {
        stop("longitude column not found: ", lon, call. = FALSE)
    }
    if (!is.null(date) && !date %in% nms) {
        stop("date column not found: ", date, call. = FALSE)
    }

    out_ids <- .microreact_clean_label(tips)
    out <- data.frame(ID = out_ids, check.names = FALSE,
                      stringsAsFactors = FALSE)
    for (col in setdiff(nms, c(lat, lon, date, "ID"))) {
        v <- src[[col]]
        if (is.factor(v)) v <- as.character(v)
        out[[col]] <- v
    }
    if (!is.null(lat)) out$Latitude <- src[[lat]]
    if (!is.null(lon)) out$Longitude <- src[[lon]]
    if (!is.null(date)) {
        dv <- .microreact_as_date(src[[date]])
        out$Year <- as.integer(format(dv, "%Y"))
        out$Month <- as.integer(format(dv, "%m"))
        out$Day <- as.integer(format(dv, "%d"))
    }

    tree_file <- paste0(file, ".nwk")
    meta_file <- paste0(file, ".tsv")
    ape::write.tree(x@phylo, file = tree_file)
    utils::write.table(out, file = meta_file, sep = "\t", quote = FALSE,
                       row.names = FALSE, na = "")
    invisible(list(tree = tree_file, metadata = meta_file))
}

#' Read Microreact tree and metadata files
#'
#' Reads a Newick tree and a Microreact-style metadata table (for example the
#' \code{.nwk} and \code{.tsv} files written by \code{write.microreact()}) into
#' a treedata object. Metadata rows are matched to tree tips by the \code{ID}
#' column.
#'
#' @param tree path to a Newick tree file, or a phylo object.
#' @param metadata path to a CSV/TSV metadata file, or a data frame. It must
#'   contain an \code{ID} column (or \code{label}, or the first column is used).
#' @param sep field separator of the metadata file. When \code{NULL}, a comma is
#'   used for \code{.csv} files and a tab otherwise.
#' @param ... additional arguments passed to \code{read.csv()} or
#'   \code{read.delim()}.
#' @return a treedata object with the metadata attached to the tips.
#' @export
#' @examples
#' tr <- read.nextstrain.json(
#'   system.file("extdata", "nextstrain.json", "minimal_v2.json", package="treeio")
#' )
#' out <- tempfile()
#' write.microreact(tr, out)
#' read.microreact(paste0(out, ".nwk"), paste0(out, ".tsv"))
read.microreact <- function(tree, metadata, sep = NULL, ...) {
    if (inherits(tree, "phylo")) {
        phy <- tree
    } else if (is.character(tree) && length(tree) == 1 && file.exists(tree)) {
        phy <- ape::read.tree(tree)
    } else {
        stop("`tree` should be a path to a Newick file or a phylo object",
             call. = FALSE)
    }
    if (is.data.frame(metadata)) {
        md <- metadata
    } else if (is.character(metadata) && length(metadata) == 1 &&
               file.exists(metadata)) {
        if (is.null(sep)) {
            sep <- if (grepl("\\.csv$", metadata, ignore.case = TRUE)) "," else "\t"
        }
        md <- if (identical(sep, ",")) {
            utils::read.csv(metadata, check.names = FALSE,
                            stringsAsFactors = FALSE, ...)
        } else {
            utils::read.delim(metadata, sep = sep, check.names = FALSE,
                              stringsAsFactors = FALSE, ...)
        }
    } else {
        stop("`metadata` should be a path to a metadata file or a data frame",
             call. = FALSE)
    }

    idcol <- .microreact_id_col(colnames(md))
    index <- match(phy$tip.label, as.character(md[[idcol]]))
    if (anyNA(index)) {
        warning(sum(is.na(index)), " tip(s) have no metadata", call. = FALSE)
    }
    dat <- md[index, setdiff(colnames(md), idcol), drop = FALSE]
    dat <- tibble::as_tibble(dat)
    dat$node <- seq_len(ape::Ntip(phy))
    dat <- dat[, c("node", setdiff(colnames(dat), "node")), drop = FALSE]

    res <- as.treedata(phy)
    res@data <- dat
    res
}
