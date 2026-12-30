##' read beast/mrbayes/mega Nexus output
##'
##'
##' @rdname beast-parser
##' @title read.beast
##' @param file beast file
##' @param threads number of threads for multithreading (default: 1)
##' @param verbose set TRUE to log progress (default: FALSE)
##' @return treedata object
##' @importFrom ape read.nexus
##' @export
##' @author Guangchuang Yu \url{https://guangchuangyu.github.io}
##' @examples
##' file <- system.file("extdata/BEAST", "beast_mcc.tree", package="treeio")
##' read.beast(file)
read.beast <- function(file, threads = 1, verbose = FALSE) {
    text <- readLines(file)

    treetext <- read.treetext_beast(text)
    ## read.tree() does not report a text that is not a Newick tree, it parses
    ## fragments of it into a meaningless tree and it may crash the R session,
    ## e.g. the tabular output of MEGA
    treetext <- find_newick(treetext,
                            paste0("Please note that 'read.beast' parses a ",
                                   "Nexus file that contains a tree (the ",
                                   "output of BEAST, MrBayes or MEGA); use ",
                                   "'read.mega_tabular()' for the tabular ",
                                   "output of MEGA."))
    stats <- read.stats_beast(text, treetext, threads = threads, verbose = verbose)
    if (verbose) {
        cat("reading phylo...\n")
    }
    phylo <- read.phylo_beast(file, text, treetext)
    if (verbose) {
        cat("done reading phylo\n")
    }

    if (length(treetext) == 1) {
        obj <- BEAST(file, treetext, stats, phylo)
    } else {
        obj <- lapply(seq_along(treetext), function(i) {
            BEAST(file, treetext[i], stats[[i]], phylo[[i]])
        })
        names(obj) <- names(phylo)
        class(obj) <- "treedataList"
    }
    return(obj)
}


##' @rdname beast-parser
##' @export
##' @examples
##' file <- system.file("extdata/MrBayes", "Gq_nxs.tre", package="treeio")
##' read.mrbayes(file)
read.mrbayes <- read.beast

##' read beast/mrbayes/mega newick file format
##'
##'
##' @rdname beast-parser
##' @title read.beast.newick
##' @param file newick file
##' @param threads number of threads for multithreading (default: 1)
##' @param verbose set TRUE to log progress (default: FALSE)
##' @return treedata object
##' @importFrom ape read.tree
##' @export
##' @author Bradley R Jones
##' @examples
##' tr <- read.beast.newick(
##'         textConnection(
##'           '(a[&rate=1]:2,(b[&rate=1.1]:1,c[&rate=0.9]:1)[&rate=1]:1);'
##'         )
##' )
read.beast.newick <- function(file, threads = 1, verbose = FALSE) {
    text <- readLines(file)
    treetext <- text
    ## read.tree() does not report a text that is not a Newick tree, it parses
    ## fragments of it into a meaningless tree and it may crash the R session
    if (!any(vapply(treetext, is_newick, logical(1))) &&
        !is_newick(paste(treetext, collapse = ""))) {
        stop("cannot find a Newick tree in the input file. ",
             "Please note that 'read.beast.newick' parses a Newick file ",
             "with an annotated tree.")
    }
    phylo <- read.tree(textConnection(treetext))

    is_translated <- any(grepl("TRANSLATE", text, ignore.case = TRUE, perl = use_perl()))

    stats <- if (length(treetext) == 1){
        read.stats_beast_internal(treetext, is_translated)
    } else {
        if (threads == 1) {
            myapply <- lapply
        } else {
            myapply <- function(...) mclapply(..., mc.cores = threads)
        }

        myapply(treetext, read.stats_beast_internal, is_translated=is_translated, verbose = verbose)
    }

    if (length(treetext) == 1) {
        obj <- BEAST(file, treetext, stats, phylo)
    } else {
        obj <- lapply(seq_along(treetext), function(i) {
            BEAST(file, treetext[i], stats[[i]], phylo[[i]])
        })
        class(obj) <- "treedataList"
    }
    return(obj)
}

#' @importFrom yulab.utils use_perl
BEAST <- function(file, treetext, stats, phylo) {
    stats$node <- gsub("\"*'*", "", stats$node, perl = use_perl())

    phylo <- remove_quote_in_tree_label(phylo)

    obj <- new("treedata",
               ## fields      = fields,
               treetext    = treetext,
               phylo       = phylo,
               data        = stats,
               file        = filename(file)
    )

    return(obj)
}

remove_quote_in_tree_label <- function(phylo) {
    if (!is.null(phylo$node.label)) {
        phylo$node.label <- gsub("\"*'*", "", phylo$node.label, perl = use_perl())
    }
    if ( !is.null(phylo$tip.label)) {
        phylo$tip.label <- gsub("\"*'*", "", phylo$tip.label, perl = use_perl())
    }
    return(phylo)
}


read.treetext_beast <- function(beast) {
    ii <- grep("begin trees;", beast, ignore.case = TRUE, perl = use_perl())
    ## a file without a tree block, e.g. the tabular output of MEGA
    if (length(ii) == 0) return(character(0))
    jj <- grep("end;", beast, ignore.case = TRUE, perl = use_perl())
    jj <- jj[jj > max(ii)][1]
    jj <- c(ii[-1], jj)

    trees <- lapply(seq_along(ii), function(i) {
        tree <- beast[(ii[i]+1):(jj[i]-1)]
        ## the tree line is 'TREE <name> = ...' and 'UTREE <name> = ...' for
        ## an unrooted tree, e.g. the output of MCMCTree and of the LSD2
        ## dating of IQ-TREE, #111
        tree <- tree[grep("^\\s*[a-zA-Z]*tree", tree, ignore.case = TRUE,
                          perl = use_perl())]
        sub("[^(]*", "", tree)
    }) %>% unlist

    return(trees)
}

read.trans_beast <- function(beast) {
    i <- grep("TRANSLATE", beast, ignore.case = TRUE, perl = use_perl())
    if (length(i) == 0) {
        return(matrix())
    }
    end <- grep(";", beast, fixed = TRUE)
    j <- end[which(end >= i[1])[1]]
    if (is.na(j)) {
        return(matrix())
    }
    lines <- beast[i[1]:j]
    lines[1] <- sub("^.*?\\bTRANSLATE\\b\\s*", "", lines[1], ignore.case = TRUE, perl = TRUE)
    lines[length(lines)] <- sub(";[^;]*$", "", lines[length(lines)], perl = TRUE)
    lines <- trimws(lines)
    lines <- lines[nzchar(lines)]
    if (length(lines) == 0L) {
        return(matrix())
    }

    ## Split comma-delimited entries outside single/double quotes
    entries <- unlist(
        strsplit(lines, "(?:'(?:''|[^'])*'|\"[^\"]*\")(*SKIP)(*F)|,", perl = TRUE),
        use.names = FALSE
    )
    entries <- trimws(entries)
    entries <- entries[nzchar(entries)]
    if (length(entries) == 0L) {
        return(matrix())
    }

    has_ws <- grepl("\\s", entries, perl = TRUE)
    entries <- entries[has_ws]
    if (length(entries) == 0L) {
        return(matrix())
    }

    keys <- sub("\\s+.*$", "", entries, perl = TRUE)
    labs <- trimws(sub("^\\S+\\s+", "", entries, perl = TRUE))

    ## Strip outer quotes while preserving internal spaces/commas and NEXUS '' escapes
    sq <- grepl("^'.*'$", labs, perl = TRUE)
    if (any(sq)) {
        labs[sq] <- gsub("''", "'", substring(labs[sq], 2L, nchar(labs[sq]) - 1L), fixed = TRUE)
    }
    dq <- !sq & grepl("^\".*\"$", labs, perl = TRUE)
    if (any(dq)) {
        labs[dq] <- substring(labs[dq], 2L, nchar(labs[dq]) - 1L)
    }

    cbind(keys, labs, deparse.level = 0)
}


## ape::read.nexus() numbers the tips by the keys of the TRANSLATE table,
## this returns a broken tree when the keys are not 1:Ntip, which is what
## MEGA writes, #132
read.phylo_beast <- function(file, beast, treetext) {
    ## read.nexus() only knows the 'TREE' keyword and fails on the 'UTREE' of
    ## an unrooted tree, e.g. the LSD2 output of IQ-TREE, #111.
    ## ape::read.nexus() also strips commas inside quoted TRANSLATE taxon labels.
    has_quoted_comma <- any(grepl("TRANSLATE", beast, ignore.case = TRUE, perl = use_perl())) &&
        any(grepl("(?:'[^']*,[^']*'|\"[^\"]*,[^\"]*\")", beast, perl = TRUE))
    phylo <- if (has_quoted_comma) NULL else try(read.nexus(file), silent = TRUE)
    if (inherits(phylo, "try-error")) {
        phylo <- NULL
    }
    if (!is.null(phylo) && is_valid_phylo(phylo)) {
        return(phylo)
    }

    ## the tips are numbered when the file has a translate table, take the
    ## labels from it; the tree text is used as it is otherwise
    res <- read.tree(text = treetext)

    trans <- read.trans_beast(beast)
    if (ncol(trans) < 2) {
        return(res)
    }

    translate_tip <- function(tr) {
        tr$tip.label <- trans[, 2][match(tr$tip.label, trans[, 1])]
        return(tr)
    }

    if (inherits(res, "multiPhylo")) {
        nms <- names(res)
        res <- lapply(res, translate_tip)
        names(res) <- nms
        class(res) <- "multiPhylo"
    } else {
        res <- translate_tip(res)
    }
    return(res)
}

is_valid_phylo <- function(phylo) {
    if (inherits(phylo, "multiPhylo")) {
        return(all(vapply(phylo, is_valid_phylo, logical(1))))
    }
    n <- Ntip(phylo) + phylo$Nnode
    return(setequal(as.vector(phylo$edge), seq_len(n)))
}


##' @importFrom parallel mclapply
read.stats_beast <- function(beast, trees, threads = 1, verbose = FALSE) {
    is_translated <- any(grepl("TRANSLATE", beast, ignore.case = TRUE, perl = use_perl()))

    if (length(trees) == 1) {
        return(read.stats_beast_internal(trees, is_translated))
    }
    if (threads == 1) {
        myapply <- lapply
    } else {
        myapply <- function(...) mclapply(..., mc.cores = threads)
    }

    res <- myapply(seq_along(trees), read.stats_beast_internal, text=trees, is_translated = is_translated, verbose=verbose, ntrees=length(trees))
    if (verbose) {
        cat("\n")
    }
    return(res)
}



read.stats_beast_internal <- function(text, is_translated, index = NULL, verbose = FALSE, ntrees = NULL) {
    if (!is.null(index)) {
        text = text[[index]]
    }

    ## use_perl() looks the option up and the annotation of every node is
    ## parsed below, it is taken once for the whole tree
    perl <- use_perl()

    phylo <- read.tree(text = text)
    tree2 <- add_pseudo_nodelabel(phylo, is_translated)

    ## node name corresponding to stats
    nn <- strsplit(tree2, split="[,\\)]", perl = perl) %>% unlist %>%
        gsub("\\(*", "", ., perl = perl) %>%
        gsub("[:;].*", "", ., perl = perl) %>%
        gsub("[ '\"]", "", ., perl = perl)

    ## the labels of the tree that has just been written are the ones
    ## add_pseudo_nodelabel() has set, the tree does not have to be parsed
    ## a second time to know them, which is one read.tree() per tree
    if (is_translated) {
        tree_label <- c(phylo$tip.label, paste0("N", seq_len(phylo$Nnode)))
    } else {
        tree_label <- c(paste0("T", seq_len(Ntip(phylo))),
                        paste0("N", seq_len(phylo$Nnode)))
    }
    root <- rootnode(phylo)
    nnode <- phylo$Nnode

    ii <- match(nn, tree_label)

    if (is_translated == TRUE) {
        ## the tips are numbered by their position, the keys of the translate
        ## table are not necessarily 1:Ntip (e.g. MEGA output), #132
        label2 <- as.character(seq_len(Ntip(phylo)))
        label2 <- c(label2, as.character(root:getNodeNum(phylo)))
    } else {
        label2 <- as.character(1:getNodeNum(phylo))
    }
    node <- label2[match(nn, tree_label)]

    ## Merge 2+ consecutive [&...][&...] blocks (MrBayes) before relocating
    ## post-branch-length [&...] blocks so every block moves together.
    text <- gsub("\\]\\[&?", ",", text, perl = perl)

    ## BEAST1 edge stat fix
   	text <- gsub("\\]:\\[&(.+?\\])", ",\\1:", text, perl = perl)
    text <- gsub(":(\\[.+?\\])", "\\1:", text, perl = perl)

    ## BEAST2 puts the partition name into the parameter name,
    ## e.g. blockcount.t:hi=0, and the extra ':' breaks the parsing below
    ## as the stats are split by ':'
    text <- gsub(":([^,\\[\\]=\\(\\)\\s]+)=", "=", text, perl = perl)

    if (grepl("\\:[0-9\\.eEL+\\-]*\\[", text, perl = perl)){
        pattern <- "(\\w+)?(:[\\+\\-]?\\d*\\.?\\d*[Ee]?[\\+\\-]?\\L*\\d*)?(\\[&.*?\\])"
        text <- gsub(pattern, "\\1\\3\\2", text)  # not PCRE compatible
    }

    stats <- strsplit(text, ":") %>% unlist
    names(stats) <- node

    stats <- stats[grep("\\[", stats, perl = perl)]
    if (length(stats) == 0L) {
        if (verbose && !is.null(index) && (index %% 100 == 0)) {
            cat("Completed (", index, " / ", ntrees, ") trees\r", sep = "")
        }
        return(tibble(node = integer(0)))
    }
    stats <- sub("[^\\[]*\\[", "", stats, perl = perl)

    stats <- sub("^&", "", stats, perl = perl)
    stats <- sub("];*$", "", stats, perl = perl)
    stats <- gsub("\"", "", stats, perl = perl)

    ## the annotation of all the nodes is split at once, a strsplit() per node
    ## was one of the bottlenecks of a large file
    stats2 <- lapply(strsplit(stats, ",", fixed = TRUE),
                     parse_annotation, perl = perl)

    m_nodes <- length(stats2)
    lens <- lengths(stats2)
    all_names <- unlist(lapply(stats2, names), use.names = FALSE)
    nn <- if (length(all_names) > 0L) sort(unique(all_names)) else character(0)
    n_cols <- length(nn)

    if (n_cols == 0L) {
        stats3 <- tibble(node = as.integer(names(stats)))
    } else {
        row_idx <- rep.int(seq_len(m_nodes), lens)
        col_idx <- match(all_names, nn)
        flat_vals <- unlist(lapply(stats2, as.list), recursive = FALSE, use.names = FALSE)

        valid <- !is.na(col_idx)
        if (!all(valid)) {
            row_idx <- row_idx[valid]
            col_idx <- col_idx[valid]
            flat_vals <- flat_vals[valid]
        }
        dedup <- !duplicated(row_idx + (col_idx - 1.0) * as.double(m_nodes))
        if (!all(dedup)) {
            row_idx <- row_idx[dedup]
            col_idx <- col_idx[dedup]
            flat_vals <- flat_vals[dedup]
        }

        by_col <- split(seq_along(col_idx), factor(col_idx, levels = seq_len(n_cols)))
        cols_out <- vector("list", n_cols + 1L)
        for (k in seq_len(n_cols)) {
            pos_k <- by_col[[k]]
            v_k <- flat_vals[pos_k]
            r_k <- row_idx[pos_k]
            if (max(lengths(v_k)) > 1L) {
                col_k <- as.list(rep(NA, m_nodes))
                col_k[r_k] <- v_k
                cols_out[[k]] <- col_k
            } else {
                u_k <- unlist(v_k, use.names = FALSE)
                col_k <- rep(u_k[NA_integer_], m_nodes)
                col_k[r_k] <- u_k
                cols_out[[k]] <- col_k
            }
        }

        cn <- gsub("(\\d+)%", "0.\\1", nn, perl = perl)
        cn <- gsub("\\(([^\\)]+)\\)", "_\\1", cn, perl = perl)
        cols_out[[n_cols + 1L]] <- as.integer(names(stats))
        names(cols_out) <- c(cn, "node")
        stats3 <- as_tibble(cols_out, .name_repair = "minimal")
    }

    if (verbose && !is.null(index) && (index %% 100 == 0)) {
        cat("Completed (", index," / ",  ntrees, ") trees\r", sep = "")
    }

    return(stats3)
}


## the annotation of a single node, e.g. 'rate=0.5,height=0.3', as a named
## vector; it used to be parsed by an anonymous function of an lapply() and
## this is called once per node, so the overhead of a pipe, of a strsplit()
## and of an as.numeric() per value was what made a large file slow
parse_annotation <- function(y, perl = TRUE) {
    # the stats information does not has always {}
    sidx1 <- grep("=", y, fixed = TRUE)
    eidx1 <- sidx1 - 1
    eidx1 <- c(eidx1[-1], length(y))
    # for better parsing [&mutation="test",name="A"] single value to key.
    sidx <- sidx1[!(sidx1==eidx1)]
    eidx <- eidx1[!(sidx1==eidx1)]

    flag <- FALSE
    if (length(sidx) > 0) {
        flag <- TRUE
        SETS <- lapply(seq_along(sidx), function(k) {
            p <- y[sidx[k]:eidx[k]]
            p <- gsub(".*=\\{", "", p, perl = perl)
            p <- gsub("\\}$", "", p, perl = perl)
            gsub(".*=", "", p, perl = perl)
        })
        names(SETS) <- gsub("=.*", "", y[sidx], perl = perl)

        kk <- unlist(lapply(seq_along(sidx), function(k) sidx[k]:eidx[k]))
        y <- y[-kk]
    }

    if (length(y) == 0) {
        ## an annotation that only holds a set, e.g. the 95% CI of an
        ## MCMCTree output; the values are kept as numbers so that they
        ## are not different from an annotation that holds more, #13
        SETS <- lapply(SETS, function(x) {
            if (is_numeric(x)) as.numeric(x) else x
        })
        return(SETS)
    }

    name <- gsub("=.*", "", y, perl = perl)
    val <- gsub(".*=", "", y, perl = perl)
    val <- gsub("^\\{", "", val, perl = perl)
    val <- gsub("\\}$", "", val, perl = perl)

    if (flag) {
        nn <- c(name, names(SETS))
    } else {
        nn <- name
    }

    res <- rep(NA, length(nn))
    names(res) <- nn

    ## one as.numeric() for all the values of the node, is_numeric() was
    ## called (and as.numeric() run twice) for every single value
    num <- !is.na(suppressWarnings(as.numeric(val)))
    if (all(num)) {
        ## the values are all numbers and the vector has to stay numeric,
        ## it is what made the columns of the stats numeric
        res[seq_along(name)] <- as.numeric(val)
    } else {
        for (i in seq_along(name)) {
            res[i] <- if (num[i]) as.numeric(val[i]) else val[i]
        }
    }
    if (flag) {
        j <- length(name)
        for (i in seq_along(SETS)) {
            if(is_numeric(SETS[[i]])) {
                res[i+j] <- list(as.numeric(SETS[[i]]))
            } else {
                res[i+j] <- SETS[i]
            }
        }
    }

    return(res)
}

add_pseudo_nodelabel <- function(phylo, translated=FALSE) {
    # When TRANSLATE is TRUE, the tip.label of tree line is
    # the node number of phylo that is parsed via read.nexus, So the
    # tip.label can not be replaced in this condition
    if (translated == TRUE) {
        phylo$node.label <- paste0("N", seq_len(Nnode(phylo)))
    } else {
        # However when TRANSLATE is not provided, the tip.label
        # of tree line is not the node number of phylo that is parsed
        # via read.nexus. Moreover, the node label does not affect
        # the node number of phylo that is parsed via read.nexus.
        # So the tip.label and node.label can be replaced in this condition.
        phylo$tip.label <- paste0("T", seq_len(Ntip(phylo)))
        phylo$node.label <- paste0("N", seq_len(Nnode(phylo)))
    }
    treetext <- write.tree(phylo)
    return(treetext)
}
