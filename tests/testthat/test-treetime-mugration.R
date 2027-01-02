test_that("read.treetime.mugration reads states and confidence", {
    dir <- system.file("extdata", "treetime_mugration", package = "treeio")
    tr <- read.treetime.mugration(dir)
    expect_s4_class(tr, "treedata")

    d <- as.data.frame(as_tibble(tr))
    expect_true("country" %in% colnames(d))
    expect_setequal(d$country, c("brazil", "china", "usa"))
    expect_equal(d$country[match("A", d$label)], "brazil")
    expect_equal(d$country[match("NODE_4", d$label)], "china")

    expect_true(all(c("prob_brazil", "prob_china", "prob_usa") %in% colnames(d)))
    expect_equal(unname(rowSums(d[, c("prob_brazil", "prob_china", "prob_usa")])),
                 rep(1, nrow(d)))
    expect_equal(d$prob_brazil[match("NODE_0", d$label)], 0.7)
    expect_equal(d$prob_china[match("NODE_2", d$label)], 0.98)

    mg <- tr@info$mugration
    expect_equal(mg$attribute, "country")
    expect_equal(unname(mg$alphabet[c("A", "B", "C")]),
                 c("brazil", "china", "usa"))
})

test_that("read.treetime.mugration handles a directory without confidence", {
    dir <- system.file("extdata", "treetime_mugration", package = "treeio")
    tmp <- tempfile()
    dir.create(tmp)
    file.copy(file.path(dir, "annotated_tree.nexus"), tmp)
    tr <- read.treetime.mugration(tmp)
    d <- as.data.frame(as_tibble(tr))
    expect_true("country" %in% colnames(d))
    expect_false(any(grepl("^prob_", colnames(d))))
})

test_that("read.treetime.mugration accepts the tree path directly", {
    dir <- system.file("extdata", "treetime_mugration", package = "treeio")
    tr <- read.treetime.mugration(file.path(dir, "annotated_tree.nexus"))
    d <- as.data.frame(as_tibble(tr))
    expect_true("prob_brazil" %in% colnames(d))
})

test_that("read.treetime.mugration errors for a missing gtr file", {
    dir <- system.file("extdata", "treetime_mugration", package = "treeio")
    expect_error(read.treetime.mugration(dir, gtr = tempfile()),
                 "gtr file does not exist")
})

test_that("read.treetime.mugration reports nodes without a confidence row", {
    dir <- system.file("extdata", "treetime_mugration", package = "treeio")
    tmp <- tempfile()
    dir.create(tmp)
    file.copy(file.path(dir, "annotated_tree.nexus"), tmp)
    file.copy(file.path(dir, "GTR.txt"), tmp)
    lines <- readLines(file.path(dir, "confidence.csv"))
    writeLines(lines[1:6], file.path(tmp, "confidence.csv"))
    expect_warning(read.treetime.mugration(tmp), "no confidence row")
})
