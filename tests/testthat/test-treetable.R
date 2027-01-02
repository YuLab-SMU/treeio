context("tree table")

make_treetable <- function(lines, ext = ".tsv") {
    f <- tempfile(fileext = ext)
    writeLines(lines, f)
    f
}

test_that("read.treetable reads a TSV tree table into a treedataList", {
    nwk1 <- "((a:1,b:1):1,c:1);"
    nwk2 <- "(a:2,b:2);"
    f <- make_treetable(c(
        "tree_id\tclone_id\tnewick\tnodes\tmethod",
        paste0("T1\tC1\t", nwk1, "\t4\tNJ"),
        paste0("T2\tC2\t", nwk2, "\t3\tML")
    ))
    on.exit(unlink(f), add = TRUE)

    res <- read.treetable(f)
    expect_true(inherits(res, "treedataList"))
    expect_true(is.list(res))
    expect_equal(length(res), 2L)
    expect_equal(names(res), c("T1", "T2"))

    for (el in res) {
        expect_true(is(el, "treedata"))
        expect_true(inherits(el@phylo, "phylo"))
    }
    expect_equal(ape::write.tree(res[[1]]@phylo),
                 ape::write.tree(ape::read.tree(text = nwk1)))
    expect_equal(ape::write.tree(res[[2]]@phylo),
                 ape::write.tree(ape::read.tree(text = nwk2)))

    md1 <- res[[1]]@info$metadata
    expect_true(is.list(md1))
    expect_equal(names(md1), c("tree_id", "clone_id", "nodes", "method"))
    expect_equal(md1$tree_id, "T1")
    expect_equal(md1$clone_id, "C1")
    expect_equal(as.numeric(md1$nodes), 4)
    expect_equal(md1$method, "NJ")
    expect_equal(res[[2]]@info$metadata$clone_id, "C2")

    tt <- attr(res, "tree_table")
    expect_true(is.data.frame(tt))
    expect_equal(nrow(tt), 2L)
    expect_equal(colnames(tt),
                 c("tree_id", "clone_id", "newick", "nodes", "method"))
    expect_equal(tt$clone_id, c("C1", "C2"))
    expect_equal(tt$newick, c(nwk1, nwk2))
})

test_that("write.treetable round-trips trees and metadata", {
    nwk1 <- "((a:1,b:1):1,c:1);"
    nwk2 <- "(a:2,b:2);"
    f <- make_treetable(c(
        "tree_id\tclone_id\tnewick\tnodes\tmethod",
        paste0("T1\tC1\t", nwk1, "\t4\tNJ"),
        paste0("T2\tC2\t", nwk2, "\t3\tML")
    ))
    on.exit(unlink(f), add = TRUE)
    res <- read.treetable(f)

    out <- tempfile(fileext = ".tsv")
    on.exit(unlink(out), add = TRUE)
    ret <- write.treetable(res, out)
    expect_equal(ret, out)

    header <- strsplit(readLines(out, n = 1L), "\t", fixed = TRUE)[[1L]]
    expect_equal(header, c("tree_id", "clone_id", "nodes", "method", "newick"))
    expect_false(any(duplicated(header)))

    back <- read.treetable(out)
    expect_true(inherits(back, "treedataList"))
    expect_equal(length(back), length(res))
    expect_equal(names(back), names(res))
    for (i in seq_along(res)) {
        expect_equal(ape::write.tree(back[[i]]@phylo),
                     ape::write.tree(res[[i]]@phylo))
        expect_equal(back[[i]]@info$metadata, res[[i]]@info$metadata)
    }
    expect_equal(attr(back, "tree_table")$clone_id, c("C1", "C2"))
})

test_that("read.treetable detects and validates the id column", {
    f <- make_treetable(c(
        "clone_id\tnewick\tnote",
        "C1\t(a:1,b:2);\tx",
        "C2\t(c:1,d:2);\ty"
    ))
    on.exit(unlink(f), add = TRUE)

    res <- read.treetable(f)
    expect_equal(names(res), c("C1", "C2"))
    expect_equal(names(res[[1]]@info$metadata), c("clone_id", "note"))

    res2 <- read.treetable(f, id = "note")
    expect_equal(names(res2), c("x", "y"))
    expect_equal(res2[[1]]@info$metadata$clone_id, "C1")

    expect_error(read.treetable(f, id = "not_a_column"), "not found")

    dup <- make_treetable(c(
        "clone_id\tnewick",
        "C1\t(a:1,b:2);",
        "C1\t(c:1,d:2);"
    ))
    on.exit(unlink(dup), add = TRUE)
    res3 <- read.treetable(dup)
    expect_equal(names(res3), make.unique(c("C1", "C1")))
    expect_equal(res3[[1]]@info$metadata$clone_id, "C1")
    expect_equal(res3[[2]]@info$metadata$clone_id, "C1")
})

test_that("read.treetable falls back to row numbers and finds alternate tree columns", {
    f <- make_treetable(c(
        "newick",
        "(a:1,b:2);",
        "(c:1,d:2);"
    ))
    on.exit(unlink(f), add = TRUE)
    res <- read.treetable(f)
    expect_equal(names(res), c("1", "2"))

    f2 <- make_treetable(c(
        "id\ttree\tmeta",
        "x\t(a:1,b:2);\t1",
        "y\t(c:1,d:2);\t2"
    ))
    on.exit(unlink(f2), add = TRUE)
    res2 <- read.treetable(f2)
    expect_equal(names(res2), c("x", "y"))
    expect_equal(as.character(res2[[1]]@info$metadata$meta), "1")
})

test_that("read.treetable supports a csv separator", {
    df <- data.frame(
        tree_id = c("T1", "T2"),
        newick = c("(a:1,b:2);", "((a:1,b:1):1,c:1);"),
        group = c("g1", "g2"),
        stringsAsFactors = FALSE
    )
    csv <- tempfile(fileext = ".csv")
    on.exit(unlink(csv), add = TRUE)
    utils::write.csv(df, csv, row.names = FALSE)

    res <- read.treetable(csv, sep = ",")
    expect_true(inherits(res, "treedataList"))
    expect_equal(names(res), c("T1", "T2"))
    expect_equal(res[[1]]@info$metadata$group, "g1")
    expect_equal(ape::write.tree(res[[1]]@phylo),
                 ape::write.tree(ape::read.tree(text = df$newick[1])))

    out <- tempfile(fileext = ".csv")
    on.exit(unlink(out), add = TRUE)
    write.treetable(res, out, sep = ",")
    back <- read.treetable(out, sep = ",")
    expect_equal(names(back), names(res))
    expect_equal(ape::write.tree(back[[2]]@phylo),
                 ape::write.tree(res[[2]]@phylo))
    expect_equal(back[[1]]@info$metadata, res[[1]]@info$metadata)
})

test_that("read.treetable reports missing Newick columns", {
    f <- make_treetable(c(
        "tree_id\tfoo",
        "T1\t(a:1,b:2);"
    ))
    on.exit(unlink(f), add = TRUE)
    expect_error(read.treetable(f), "Newick")
    expect_error(read.treetable(f, tree = "not_a_column"), "Newick")
})

test_that("read.treetable reports bad Newick with row number and id", {
    f <- make_treetable(c(
        "tree_id\tnewick",
        "good\t(a:1,b:2);",
        "bad\t(a:1,b:2"
    ))
    on.exit(unlink(f), add = TRUE)
    expect_error(read.treetable(f), "row 2")
    expect_error(read.treetable(f), "bad")

    f2 <- make_treetable(c(
        "tree_id\tnewick",
        "good\t((a:1,b:2);"
    ))
    on.exit(unlink(f2), add = TRUE)
    expect_error(read.treetable(f2), "row 1")
    expect_error(read.treetable(f2), "good")

    multi <- make_treetable(c(
        "tree_id\tnewick",
        "m\t(a:1,b:2);(c:1,d:2);"
    ))
    on.exit(unlink(multi), add = TRUE)
    expect_error(read.treetable(multi), "row 1")
    expect_error(read.treetable(multi), "single tree")
})

test_that("a single-row table still returns a treedataList", {
    f <- make_treetable(c(
        "tree_id\tnewick\tnote",
        "T1\t(a:1,b:2);\tonly"
    ))
    on.exit(unlink(f), add = TRUE)
    res <- read.treetable(f)
    expect_true(inherits(res, "treedataList"))
    expect_true(is.list(res))
    expect_equal(length(res), 1L)
    expect_false(is(res, "treedata"))
    expect_true(is(res[[1]], "treedata"))
    expect_equal(names(res), "T1")
    expect_equal(res[[1]]@info$metadata$note, "only")
})

test_that("read.treetable rejects empty tables and invalid input", {
    f <- make_treetable("tree_id\tnewick")
    on.exit(unlink(f), add = TRUE)
    expect_error(read.treetable(f), "no trees")

    empty <- tempfile(fileext = ".tsv")
    on.exit(unlink(empty), add = TRUE)
    writeLines(character(0), empty)
    expect_error(read.treetable(empty), "tree table")

    expect_error(read.treetable(42), "connection|path")
})

test_that("write.treetable handles single trees, unnamed lists and missing metadata", {
    tr1 <- ape::read.tree(text = "(a:1,b:2);")
    tr2 <- ape::read.tree(text = "(c:1,d:2);")

    f1 <- tempfile(fileext = ".tsv")
    on.exit(unlink(f1), add = TRUE)
    write.treetable(tr1, f1)
    res1 <- read.treetable(f1)
    expect_true(inherits(res1, "treedataList"))
    expect_equal(length(res1), 1L)
    expect_equal(names(res1), "1")
    expect_equal(ape::write.tree(res1[[1]]@phylo), ape::write.tree(tr1))

    f2 <- tempfile(fileext = ".tsv")
    on.exit(unlink(f2), add = TRUE)
    write.treetable(list(tr1, tr2), f2)
    tab <- utils::read.delim(f2, check.names = FALSE, quote = "")
    expect_equal(colnames(tab), c("tree_id", "newick"))
    expect_equal(as.character(tab$tree_id), c("1", "2"))

    t1 <- new("treedata", phylo = tr1)
    t1@info$metadata <- list(clone_id = "C1", species = "human")
    t2 <- new("treedata", phylo = tr2)
    t2@info$metadata <- list(clone_id = "C2")
    f3 <- tempfile(fileext = ".tsv")
    on.exit(unlink(f3), add = TRUE)
    write.treetable(list(A = t1, B = t2), f3)
    tab3 <- utils::read.delim(f3, check.names = FALSE, quote = "")
    expect_equal(colnames(tab3),
                 c("tree_id", "clone_id", "species", "newick"))
    expect_true(is.na(tab3$species[2L]))
    back <- read.treetable(f3)
    expect_equal(names(back), c("A", "B"))
    expect_equal(back[[1]]@info$metadata$species, "human")
    expect_true(is.na(back[[2]]@info$metadata$species))
})

test_that("read.treetable keeps identifiers and metadata as text", {
    f <- make_treetable(c(
        "tree_id\tclone_id\tn\tnewick",
        "12345678901234567890\t0001\t001\t(a:1,b:2);",
        "12345678901234567891\t0002\t002\t(c:1,d:2);"
    ))
    on.exit(unlink(f), add = TRUE)
    res <- read.treetable(f)
    expect_equal(names(res), c("12345678901234567890", "12345678901234567891"))
    expect_equal(res[[1]]@info$metadata$clone_id, "0001")
    expect_equal(res[[1]]@info$metadata$n, "001")
})

test_that("write.treetable quotes fields containing separators or newlines", {
    t1 <- new("treedata", phylo = ape::read.tree(text = "(a:1,b:2);"))
    t1@info$metadata <- list(note = "col1\tcol2", method = "NJ")
    t2 <- new("treedata", phylo = ape::read.tree(text = "(c:1,d:2);"))
    t2@info$metadata <- list(note = "line1\nline2", method = "ML")
    out <- tempfile(fileext = ".tsv")
    on.exit(unlink(out), add = TRUE)
    write.treetable(list(T1 = t1, T2 = t2), out)
    back <- read.treetable(out)
    expect_equal(back[[1]]@info$metadata$note, "col1\tcol2")
    expect_equal(back[[2]]@info$metadata$note, "line1\nline2")
    expect_equal(back[[1]]@info$metadata$tree_id, "T1")
})

test_that("read.treetable reads quoted TSV produced by write.table", {
    df <- data.frame(tree_id = "T1", newick = "(a:1,b:2);", note = "x",
                     check.names = FALSE, stringsAsFactors = FALSE)
    f <- tempfile(fileext = ".tsv")
    on.exit(unlink(f), add = TRUE)
    utils::write.table(df, f, sep = "\t", row.names = FALSE)
    res <- read.treetable(f)
    expect_equal(names(res), "T1")
    expect_equal(res[[1]]@info$metadata$note, "x")
})

test_that("read.treetable accepts NEXUS-tagged and unterminated Newick", {
    f <- make_treetable(c(
        "tree_id\tnewick",
        "T1\t[&R] (a:1,b:2);",
        "T2\t[&U] (c:1,d:2);",
        "T3\t(e:1,f:2)"
    ))
    on.exit(unlink(f), add = TRUE)
    res <- read.treetable(f)
    expect_equal(names(res), c("T1", "T2", "T3"))
})

test_that("write.treetable round-trips quotes in CSV fields", {
    t1 <- new("treedata", phylo = ape::read.tree(text = "(a:1,b:2);"))
    t1@info$metadata <- list(q = 'he said "hi"')
    out <- tempfile(fileext = ".csv")
    on.exit(unlink(out), add = TRUE)
    write.treetable(list(T1 = t1), out, sep = ",")
    back <- read.treetable(out, sep = ",")
    expect_equal(back[[1]]@info$metadata$q, 'he said "hi"')
})

test_that("write.treetable writes Date metadata as readable strings", {
    t1 <- new("treedata", phylo = ape::read.tree(text = "(a:1,b:2);"))
    t1@info$metadata <- list(date = as.Date("2020-01-02"))
    out <- tempfile(fileext = ".tsv")
    on.exit(unlink(out), add = TRUE)
    write.treetable(list(T1 = t1), out)
    back <- read.treetable(out)
    expect_equal(back[[1]]@info$metadata$date, "2020-01-02")
})
