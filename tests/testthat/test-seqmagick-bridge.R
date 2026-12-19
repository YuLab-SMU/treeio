context("seqmagick bridge")

skip_if_not_installed("seqmagick")

## The seqmagick conversion bridge is only active when the installed
## seqmagick is recent enough to provide the new helpers.
.bridge_ok <- requireNamespace("seqmagick", quietly = TRUE) &&
    exists("as.dnabin", envir = asNamespace("seqmagick"), inherits = FALSE) &&
    exists("as.aabin", envir = asNamespace("seqmagick"), inherits = FALSE) &&
    exists("fa_read", envir = asNamespace("seqmagick"), inherits = FALSE) &&
    exists("phy_read", envir = asNamespace("seqmagick"), inherits = FALSE)

test_that("read.fasta returns a DNAbin with correct names and sequences", {
    f <- tempfile(fileext = ".fa")
    on.exit(unlink(f), add = TRUE)
    writeLines(c(">seqA", "ACGTACGTAC", ">seqB", "TTGACCAA"), f)

    x <- read.fasta(f)
    expect_s3_class(x, "DNAbin")
    expect_equal(names(x), c("seqA", "seqB"))
    expect_equal(toupper(paste(as.character(x[[1]]), collapse = "")), "ACGTACGTAC")
    expect_equal(toupper(paste(as.character(x[[2]]), collapse = "")), "TTGACCAA")
})

test_that("read.fasta(type = 'AA') returns an AAbin with correct names and sequences", {
    f <- tempfile(fileext = ".fa")
    on.exit(unlink(f), add = TRUE)
    writeLines(c(">protA", "MKWVTEMKWVTE", ">protB", "MKWWTE"), f)

    x <- read.fasta(f, type = "AA")
    expect_s3_class(x, "AAbin")
    expect_equal(names(x), c("protA", "protB"))
    expect_equal(toupper(paste(as.character(x[[1]]), collapse = "")), "MKWVTEMKWVTE")
    expect_equal(toupper(paste(as.character(x[[2]]), collapse = "")), "MKWWTE")
})

test_that("read.fasta bridge output matches the seqmagick converters", {
    skip_if_not(.bridge_ok, "seqmagick conversion bridge is not available")

    f <- tempfile(fileext = ".fa")
    on.exit(unlink(f), add = TRUE)
    writeLines(c(">seqA", "ACGTACGTAC", ">seqB", "TTGACCAA"), f)
    expect_equal(read.fasta(f),
                 seqmagick::as.dnabin(seqmagick::fa_read(f, type = "auto")))

    a <- tempfile(fileext = ".fa")
    on.exit(unlink(a), add = TRUE)
    writeLines(c(">protA", "MKWVTEMKWVTE", ">protB", "MKWWTE"), a)
    expect_equal(read.fasta(a, type = "AA"),
                 seqmagick::as.aabin(seqmagick::fa_read(a, type = "AA")))
})

test_that("read.fasta handles a gzipped FASTA file", {
    f <- tempfile(fileext = ".fa.gz")
    on.exit(unlink(f), add = TRUE)
    gz <- gzfile(f, "w")
    writeLines(c(">gzA", "ACGTACGT", ">gzB", "TTTTGGGG"), gz)
    close(gz)

    x <- read.fasta(f)
    expect_s3_class(x, "DNAbin")
    expect_equal(names(x), c("gzA", "gzB"))
    expect_equal(toupper(paste(as.character(x[[1]]), collapse = "")), "ACGTACGT")
})

test_that("read.phylip.seq returns a DNAbin of 15 named sequences for sample.phy", {
    phyfile <- system.file("extdata", "sample.phy", package = "treeio")
    x <- read.phylip.seq(phyfile)

    expect_s3_class(x, "DNAbin")
    expect_length(x, 15)
    expect_true(all(nzchar(names(x))))
    expect_equal(names(x), LETTERS[1:15])
})

test_that("read.phylip still returns a treedata with a correct tip_seq", {
    phyfile <- system.file("extdata", "sample.phy", package = "treeio")
    x <- read.phylip(phyfile)

    expect_s4_class(x, "treedata")
    expect_length(x@tip_seq, 15)
})

test_that("read.hyphy.seq reads HyPhy NEXUS sequences via seqmagick", {
    f <- system.file("extdata", "HYPHY", "ancseq.nex", package = "treeio")
    x <- read.hyphy.seq(f)

    expect_s3_class(x, "DNAbin")
    expect_length(x, 13)
    expect_identical(names(x),
                     c("Node1", "Node2", "Node3", "Node4", "Node5",
                       "Node12", "Node13", "Node15", "Node18", "Node20",
                       "Node22", "Node24", "Node26"))
    expect_identical(attr(x, "seq_type"), "NT")
})
