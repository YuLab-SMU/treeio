##' @importFrom ape as.DNAbin
string2DNAbin <- function(seqs) {
    seqlist <- strsplit(seqs, "")
    names(seqlist) <- names(seqs)
    as.DNAbin(seqlist)
}

## seq2codon <- function(x) {
##     substring(x, first=seq(1, nchar(x)-2, 3), last=seq(3, nchar(x), 3))
## }

## codon2AA <- function(codon) {
##     ## a genetic code name vector
##     aa <- Biostrings::GENETIC_CODE[codon]
##     aa[is.na(aa)] <- "X"
##     return(aa)
## }



##' read FASTA file
##'
##' This function supports both DNA or AA sequences
##' @title read.fasta
##' @param fasta fasta file
##' @param type sequence type of the input file, one of 'NT' or 'AA'.
##' Default is 'auto' and guess the sequence type automatically 
##' @return DNAbin or AAbin object
##' @export
##' @author Guangchuang Yu
read.fasta <- function(fasta, type = "auto") {
    type <- match.arg(type, c("auto", "NT", "AA"))

    mapped_type <- switch(type, auto = "auto", NT = "DNA", AA = "AA")
    x <- seqmagick::fa_read(fasta, type = mapped_type)
    if (methods::is(x, "AAStringSet")) {
        return(seqmagick::as.aabin(x))
    }
    ## DNAStringSet (or RNAStringSet, for which as.dnabin warns and
    ## converts U to T) both map to an ape DNAbin.
    seqmagick::as.dnabin(x)
}
