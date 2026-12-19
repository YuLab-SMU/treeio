##' parsing phylip tree format
##'
##'
##' @title read.phylip
##' @param file phylip file
##' @return an instance of 'phylip'
##' @export
##' @examples
##' phyfile <- system.file("extdata", "sample.phy", package="treeio")
##' read.phylip(phyfile)
##' @author Guangchuang Yu
read.phylip <- function(file) {
    tree <- read.phylip.tree(file)
    if (is(tree, 'multiPhylo')) {
        msg <- paste("input file contains multiple trees and",
                     "it is currently not supported ...")
        stop(msg)
    }
    new("treedata",
        file = filename(file),
        phylo = tree,
        tip_seq = read.phylip.seq(file)
        )
}

##' read aligned sequences from phylip format
##'
##'
##' @title read.phylip.seq
##' @param file phylip file, currently only sequential format is supported
##' @return DNAbin object
##' @export
##' @author Guangchuang Yu
##' @references \url{http://evolution.genetics.washington.edu/phylip/doc/sequence.html}
read.phylip.seq <- function(file) {
    x <- seqmagick::phy_read(file)
    if (methods::is(x, "AAStringSet")) {
        out <- seqmagick::as.aabin(x)
    } else {
        out <- seqmagick::as.dnabin(x)
    }
    attr(out, "seq_type") <- get_seqtype(as.character(x)[1])
    out
}


##' parse tree from phylip file
##'
##'
##' @title read.phylip.tree
##' @param file phylip file
##' @return phylo or multiPhylo object
##' @export
##' @author Guangchuang Yu
read.phylip.tree <- function(file) {
    phylip <- readLines(file)
    i <- grep("^\\d+$", phylip)
    if (length(i) != 1) {
        stop("input file is not phylip tree format...")
    }
    n <- length(phylip)
    ntree <- as.numeric(phylip[i])
    trees <- read.tree(text=phylip[(i+1):n])
    return(trees)
}

getPhyInfo <- function(phy) {
    line1 <- readLines(phy, n=1)
    res <- strsplit(line1, split="\\s")[[1]]
    res <- res[res != ""]

    return(list(num=as.numeric(res[1]), width=as.numeric(res[2])))
}
