#' Read TreeTime mugration output
#'
#' Reads the output of \code{treetime mugration} into a treedata object. The
#' annotated tree provides the discrete ancestral state at every node; when a
#' confidence file is present, the marginal state probabilities are attached
#' as well.
#'
#' @param x directory containing the TreeTime mugration output
#'   (\code{annotated_tree.nexus}, \code{GTR.txt} and optionally
#'   \code{confidence.csv}), or the path to the annotated tree file.
#' @param tree path to the annotated tree nexus file. Defaults to
#'   \code{annotated_tree.nexus} in \code{x}.
#' @param confidence path to \code{confidence.csv}. Defaults to the file with
#'   that name in the same directory, if present.
#' @param gtr path to \code{GTR.txt} (used to map the alphabet letters of the
#'   confidence table to state names). Defaults to the file in the same
#'   directory, if present.
#' @param attribute name of the discrete trait. When \code{NULL}, it is
#'   inferred from the node annotations in the tree (for example
#'   \code{[&country="brazil"]}).
#' @param prefix prefix for the probability columns, defaults to \code{"prob_"}.
#' @return a treedata object. The node state is stored in the column named by
#'   \code{attribute}; marginal probabilities, when available, are stored in
#'   columns named \code{paste0(prefix, state)}. The attribute, alphabet and
#'   input files are recorded in \code{@info$mugration}.
#' @export
#' @examples
#' dir <- system.file("extdata", "treetime_mugration", package="treeio")
#' tr <- read.treetime.mugration(dir)
#' tr
read.treetime.mugration <- function(x, tree = NULL, confidence = NULL, gtr = NULL,
                                    attribute = NULL, prefix = "prob_") {
    if (!is.character(x) || length(x) != 1) {
        stop("`x` should be a single path", call. = FALSE)
    }
    if (is.null(tree)) {
        if (dir.exists(x)) {
            dir <- x
            cand <- list.files(dir, pattern = "annotated_tree\\.nexus$",
                               full.names = TRUE, ignore.case = TRUE)
            if (!length(cand)) {
                cand <- list.files(dir, pattern = "\\.nexus$",
                                   full.names = TRUE, ignore.case = TRUE)
            }
            if (length(cand) != 1) {
                stop("cannot find a unique annotated tree nexus in `", x, "`",
                     call. = FALSE)
            }
            tree <- cand
        } else if (file.exists(x)) {
            tree <- x
            dir <- dirname(x)
        } else {
            stop("`x` does not exist: ", x, call. = FALSE)
        }
    } else {
        if (!file.exists(tree)) {
            stop("tree file does not exist: ", tree, call. = FALSE)
        }
        dir <- dirname(tree)
    }

    if (is.null(confidence)) {
        cand <- list.files(dir, pattern = "confidence\\.csv$",
                           full.names = TRUE, ignore.case = TRUE)
        if (length(cand) == 1) confidence <- cand
    }
    if (is.null(gtr)) {
        cand <- list.files(dir, pattern = "GTR\\.txt$",
                           full.names = TRUE, ignore.case = TRUE)
        if (length(cand) == 1) gtr <- cand
    }
    if (!is.null(gtr) && !file.exists(gtr)) {
        stop("gtr file does not exist: ", gtr, call. = FALSE)
    }

    text <- readLines(tree)
    treetext <- read.treetext_beast(text)
    if (!length(treetext)) {
        stop("cannot find a tree in `", tree, "`", call. = FALSE)
    }
    if (length(treetext) > 1) {
        warning("multiple trees found; using the first one", call. = FALSE)
        treetext <- treetext[1]
    }
    res <- read.beast.newick(textConnection(treetext))

    if (is.null(attribute)) {
        m <- regexpr("\\[&\\s*[A-Za-z0-9_.-]+\\s*=", treetext)
        if (m[1] == -1) {
            stop("cannot infer the attribute from tree comments; supply `attribute`",
                 call. = FALSE)
        }
        attribute <- regmatches(treetext, m)
        attribute <- sub("=$", "", sub("^\\[&\\s*", "", attribute))
        attribute <- trimws(attribute)
    }
    if (!attribute %in% colnames(res@data)) {
        stop("attribute `", attribute, "` was not found in the tree annotations",
             call. = FALSE)
    }

    state_map <- NULL
    if (!is.null(gtr) && file.exists(gtr)) {
        glines <- readLines(gtr)
        hit <- grep("^\\s*[A-Z]:\\s+", glines)
        if (length(hit)) {
            entries <- sub("^\\s*", "", glines[hit])
            letters <- sub(":.*$", "", entries)
            states <- trimws(sub("^[A-Z]:\\s*", "", entries))
            state_map <- stats::setNames(states, letters)
        }
    }

    prob_cols <- character(0)
    if (!is.null(confidence)) {
        if (!file.exists(confidence)) {
            stop("confidence file does not exist: ", confidence, call. = FALSE)
        }
        lines <- readLines(confidence)
        lines <- lines[nzchar(trimws(lines))]
        if (!length(lines)) {
            stop("empty confidence file: ", confidence, call. = FALSE)
        }
        header <- sub("^\\s*#\\s*", "", lines[1])
        conf_df <- utils::read.csv(text = c(header, lines[-1]),
                                   check.names = FALSE, strip.white = TRUE,
                                   stringsAsFactors = FALSE)
        names(conf_df) <- trimws(names(conf_df))
        node_name <- as.character(conf_df[[1]])
        tbl <- tidytree::as_tibble(res)
        index <- match(node_name, tbl$label)
        if (anyNA(index)) {
            missing <- is.na(index)
            index[missing] <- match(node_name[missing], as.character(tbl$node))
        }
        if (anyNA(index)) {
            warning(sum(is.na(index)), " confidence row(s) did not match any node",
                    call. = FALSE)
        }
        matched_nodes <- unique(index[!is.na(index)])
        missing_nodes <- setdiff(seq_len(nrow(tbl)), matched_nodes)
        if (length(missing_nodes)) {
            warning(length(missing_nodes),
                    " node(s) have no confidence row", call. = FALSE)
        }

        prob_cols <- names(conf_df)[-1]
        mapped <- prob_cols
        if (!is.null(state_map)) {
            mapped <- unname(state_map[prob_cols])
            unmatched <- is.na(mapped)
            if (any(unmatched)) {
                warning(sum(unmatched), " confidence column(s) had no state mapping",
                        call. = FALSE)
                mapped[unmatched] <- prob_cols[unmatched]
            }
        }
        new_names <- paste0(prefix, mapped)

        data <- as.data.frame(res@data)
        data_index <- match(as.integer(as.character(data$node)), index)
        for (j in seq_along(prob_cols)) {
            data[[new_names[j]]] <- as.numeric(conf_df[[prob_cols[j]]][data_index])
        }
        res@data <- tibble::as_tibble(data)
    }

    res@info$mugration <- list(
        attribute = attribute,
        alphabet = if (is.null(state_map)) prob_cols else state_map,
        tree_file = tree,
        gtr_file = if (!is.null(gtr) && file.exists(gtr)) gtr else NULL,
        confidence_file = if (!is.null(confidence) && file.exists(confidence)) confidence else NULL
    )
    res
}
