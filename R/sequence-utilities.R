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



## read the first sequence of a FASTA file (works for gzip-compressed files)
.fasta_read_sample <- function(fasta, n = 50L) {
    con <- file(fasta, "rb")
    magic <- tryCatch(readBin(con, "raw", 2L), error = function(e) raw(0))
    close(con)
    if (length(magic) >= 2L && magic[1] == as.raw(0x1f) &&
        magic[2] == as.raw(0x8b)) {
        con <- gzfile(fasta, "rt")
    } else {
        con <- file(fasta, "rt")
    }
    on.exit(close(con), add = TRUE)
    readLines(con, n = n, warn = FALSE)
}

## guess whether a FASTA file holds nucleotide or amino-acid sequences.
## seqmagick's auto detection treats any sequence made of IUPAC nucleotide
## letters as DNA (e.g. an all-IUPAC protein) and fails on protein sequences
## containing U, so use the same frequency rule as the old implementation:
## a sequence is nucleotide when it only contains A/C/G/T/U/N/gap, or when
## more than 90% of its letters are A/C/G/T/X/N/gap.
.guess_fasta_type <- function(fasta) {
    lines <- tryCatch(.fasta_read_sample(fasta),
                      error = function(e) character(0))
    if (!length(lines)) return("NT")
    started <- FALSE
    seq_lines <- character(0)
    for (ln in lines) {
        if (grepl("^\\s*>", ln)) {
            if (started) break
            started <- TRUE
            next
        }
        if (started) seq_lines <- c(seq_lines, ln)
    }
    if (!length(seq_lines)) {
        seq_lines <- lines[!grepl("^\\s*>", lines)]
    }
    if (!length(seq_lines)) return("NT")
    chars <- toupper(strsplit(paste0(seq_lines, collapse = ""), "")[[1]])
    chars <- chars[chars %in% c(LETTERS, "-", "*", ".")]
    if (!length(chars)) return("NT")
    if (all(chars %in% c("A", "C", "G", "T", "U", "N", "-", "."))) {
        return("NT")
    }
    core <- chars %in% c("A", "C", "G", "T", "X", "N", "-")
    if (mean(core) > 0.9 && any(chars %in% c("A", "C", "G", "T", "N"))) {
        return("NT")
    }
    "AA"
}

## seqmagick only reads files; materialise a connection into a tempfile
.seqmagick_input_file <- function(file, ext = "") {
    if (inherits(file, "connection")) {
        lines <- readLines(file, warn = FALSE)
        tmp <- tempfile(fileext = ext)
        writeLines(lines, tmp)
        return(list(path = tmp, cleanup = TRUE))
    }
    list(path = file, cleanup = FALSE)
}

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

    if (type == "auto") {
        type <- .guess_fasta_type(fasta)
    }

    if (type == "AA") {
        x <- seqmagick::fa_read(fasta, type = "AA")
        return(seqmagick::as.aabin(x))
    }

    ## nucleotide: try DNA first; RNA with U is not a valid DNAStringSet,
    ## so fall back to seqmagick's auto reading and let as.dnabin() convert
    ## U to T (with a warning)
    x <- tryCatch(
        seqmagick::fa_read(fasta, type = "DNA"),
        error = function(e) seqmagick::fa_read(fasta, type = "auto")
    )
    seqmagick::as.dnabin(x)
}
