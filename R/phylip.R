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
##' @param file phylip file, sequential or interleaved format
##' @return DNAbin or AAbin object
##' @export
##' @author Guangchuang Yu
##' @references \url{http://evolution.genetics.washington.edu/phylip/doc/sequence.html}
read.phylip.seq <- function(file) {
    input <- .seqmagick_input_file(file, ext = ".phy")
    on.exit(if (input$cleanup) unlink(input$path), add = TRUE)
    x <- seqmagick::phy_read(input$path)
    if (methods::is(x, "AAStringSet")) {
        out <- seqmagick::as.aabin(x)
        seq_type <- "AA"
    } else {
        out <- seqmagick::as.dnabin(x)
        seq_type <- "NT"
    }
    attr(out, "seq_type") <- seq_type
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
