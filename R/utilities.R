
check_edgelist <- function(edgelist) {
    if (dim(edgelist)[2] < 2)
        stop("input should be a matrix of edge list that holds the relationships in the first two columns")
    if (length(unique(edgelist[,1,drop=TRUE])) > length(unique(edgelist[,2,drop=TRUE]))) {
        children <- edgelist[,1,drop=TRUE]
        parents <- edgelist[,2,drop=TRUE]
    } else {
        children <- edgelist[,2,drop = TRUE]
        parents <- edgelist[,1,drop = TRUE]
    }
    root1 <- unique(parents[!(parents %in% children)])
    root2 <- unique(parents[parents == children])
    if ((length(root1) != 1 && length(root2) != 1 )|| any(duplicated(children)))
        stop("Cannot find root. network is not a tree!")
    if (length(root1) != 1 && length(root2) == 1){
        indx <- parents != children
        parents <- parents[indx]
        children <- children[indx]
        edge <- matrix(c(parents, children), ncol=2)
        attr(edge, "indx") <- indx
    }else{
        edge <- matrix(c(parents, children), ncol=2)
    }
    return (edge)
}


is_numeric <- function(x) !anyNA(suppressWarnings(as.numeric(as.character(x))))

filename <- function(file) {
    ## textConnection(text_string) will work just like a file
    ## in this case, just set the filename as ""
    file_name <- ""
    if (is.character(file)) {
        file_name <- file
    }
    return(file_name)
}

jplace_treetext_to_phylo <- function(tree.text) {
    ## Move edge label {edge_num} or v1.0 [edge_num] (with or without :branch_length)
    ## into node/tip label separated by @@ so ape::read.tree() preserves edge numbers.
    tr <- tree.text
    if (grepl("\\{(\\d+)\\}", tr, perl = TRUE)) {
        tr <- gsub("(:[+-]?(?:\\d+\\.?\\d*|\\.\\d+)(?:[eE][+-]?\\d+)?)?\\{(\\d+)\\}",
                   "@@\\2\\1", tr, perl = TRUE)
    } else if (grepl("\\[(\\d+)\\]", tr, perl = TRUE)) {
        message("The version of jplace file is 1.0.")
        tr <- gsub("(:[+-]?(?:\\d+\\.?\\d*|\\.\\d+)(?:[eE][+-]?\\d+)?)?\\[(\\d+)\\]",
                   "@@\\2\\1", tr, perl = TRUE)
    }
    phylo <- read.tree(text = tr)
    has_tip_tag <- !is.null(phylo$tip.label) && any(grepl("@@\\d+", phylo$tip.label, perl = TRUE))
    has_node_tag <- !is.null(phylo$node.label) && any(grepl("@@\\d+|\\{\\d+\\}|\\[\\d+\\]", phylo$node.label, perl = TRUE))
    if (has_tip_tag || has_node_tag) {
        extract_tag <- function(lbl) {
            if (is.null(lbl)) return(numeric(0))
            has <- grepl("@@\\d+", lbl, perl = TRUE)
            out <- rep(NA_real_, length(lbl))
            if (any(has)) {
                out[has] <- as.numeric(sub("^.*@@(\\d+).*$", "\\1", lbl[has], perl = TRUE))
            }
            out
        }
        if (!is.null(phylo$node.label) && length(phylo$node.label) >= 1L) {
            phylo$node.label[1L] <- gsub("(.*)\\{(\\d+)\\}", "\\1@@\\2", phylo$node.label[1L], perl = TRUE)
            phylo$node.label[1L] <- gsub("(.*)\\[(\\d+)\\]", "\\1@@\\2", phylo$node.label[1L], perl = TRUE)
        }
        tip.edgeNum <- extract_tag(phylo$tip.label)
        node.edgeNum <- if (is.null(phylo$node.label)) {
            rep(NA_real_, Nnode(phylo))
        } else {
            extract_tag(phylo$node.label)
        }
        phylo$tip.label <- gsub("@@\\d+", "", phylo$tip.label, perl = TRUE)
        if (!is.null(phylo$node.label)) {
            phylo$node.label <- gsub("@@\\d+", "", phylo$node.label, perl = TRUE)
            if (all(phylo$node.label == "")) {
                phylo$node.label <- NULL
            }
        }

        N <- getNodeNum(phylo)
        edgeNum.df <- data.frame(node = seq_len(N), edgeNum = c(tip.edgeNum, node.edgeNum))
        edgeNum.df <- edgeNum.df[!is.na(edgeNum.df[, 2L]), , drop = FALSE]
        rownames(edgeNum.df) <- NULL
        attr(phylo, "edgeNum") <- edgeNum.df
    }

    return(phylo)
}


##' convert edge number to node number for EPA/pplacer output
##'
##'
##' @title edgeNum2nodeNum
##' @param jp a \code{jplace} object
##' @param edgeNum the edge number of a placement, the \code{edge_num} column
##' of a jplace file. EPA and pplacer number the edges by a post-order
##' traversal, they are not the row numbers of \code{jp@phylo$edge}
##' @return the node number of the reference tree, \code{NA} for an edge
##' number that is not in the tree
##' @export
##' @examples
##' jpfile <- system.file("extdata", "sample.jplace", package="treeio")
##' jp <- read.jplace(jpfile)
##' edgeNum2nodeNum(jp, c(0, 1, 2))
##' @author Guangchuang Yu
edgeNum2nodeNum <- function(jp, edgeNum) {
    edges <- attr(jp@phylo, "edgeNum")
    if (is.null(edges) || nrow(edges) == 0L) {
        return(rep(NA_integer_, length(edgeNum)))
    }
    edges$node[match(edgeNum, edges$edgeNum)]
}

is.tree <- function(x) {
    tree_class <- c("phylo",
                    "phylo4",
                    "jplace",
                    "treedata")

    if (inherits(x, tree_class)) {
        return(TRUE)
    }
    return(FALSE)
}

##' @importFrom methods .hasSlot is missingArg new slot slot<-
has.slot <- function(object, slotName) {
    if (!isS4(object)) {
        return(FALSE)
    }
    .hasSlot(object, slotName)
}

.rev.edge <- function(x, nodes, index){
    ind <- x[,index] %in% nodes
    if (sum(ind)>=1){
        x[ind,] <- t(apply(matrix(x[ind,], ncol=2),1,rev))
    }
    return(x)
}

.check.no.tree.network <- function(x, nodes){
    is.tree <- length(table(x)) - nrow(x) != 1
    is.tree || any(((x[,1] %in% nodes) + (x[,2] %in% nodes)) ==2) || sum(x[,1]==x[,2])>1
}
