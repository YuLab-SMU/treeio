context("nextstrain json")

library(treeio)

file <- system.file("extdata/nextstrain.json", "minimal_v2.json", package="treeio")
tr <- read.nextstrain.json(file)

test_that("read.nextstrain.json works", {
    expect_s4_class(tr, "treedata")
    expect_s3_class(tr@phylo, "phylo")
    expect_false(is.null(tr@phylo$edge.length))
    expect_true("num_date" %in% colnames(tr@data))
})

## the divergence is the number of mutations, and a node with a character
## attribute used to turn its 'div' into a character, #126
div <- read.nextstrain.json(
    system.file("extdata/nextstrain.json", "divergence_v2.json", package="treeio")
)

test_that("read.nextstrain.json works for a divergence tree", {
    expect_s4_class(div, "treedata")
    expect_equal(sort(div@phylo$tip.label), c("A", "C", "D"))

    d <- as.data.frame(as_tibble(div))
    ## div is numeric for every node, the branch length is div - div(parent)
    expect_true(is.numeric(d$div))
    i <- match(c("A", "C", "D"), d$label)
    expect_equal(d$div[i], c(2, 5, 4))
    expect_equal(d$branch.length[i], c(2, 2, 1))

    ## the character attribute is kept as it is
    expect_equal(d$author[match("NODE_0000001", d$label)], "someone")
})

test_that("read.nextstrain.json can derive a time-scaled tree", {
    file <- system.file("extdata", "nextstrain.json", "minimal_v2.json", package="treeio")
    tr <- read.nextstrain.json(file, branch.length = "num_date")
    d <- as.data.frame(as_tibble(tr))
    parent <- match(d$parent, d$node)
    idx <- d$node != d$parent
    expect_equal(d$branch.length[idx], (d$num_date - d$num_date[parent])[idx],
                 ignore_attr = TRUE)
    expect_equal(sort(tr@phylo$tip.label, na.last = TRUE),
                 sort(read.nextstrain.json(file)@phylo$tip.label, na.last = TRUE))
})

test_that("read.nextstrain.json keeps metadata and branch attributes", {
    file <- system.file("extdata", "nextstrain.json", "mutations_v2.json", package="treeio")
    tr <- read.nextstrain.json(file)
    expect_equal(tr@info$meta$title, "mutations test")
    expect_equal(tr@info$version, "v2")
    expect_true("branch_attrs" %in% colnames(tr@data))
    d <- as.data.frame(as_tibble(tr))
    expect_equal(d$branch_attrs[[match("t1", d$label)]]$mutations$HA, "A1G")
    expect_equal(d$branch_attrs[[match("t1", d$label)]]$mutations$MP, "C2T")
    expect_null(d$branch_attrs[[match("root", d$label)]])
})

test_that("write.nextstrain.json round-trips a Nextstrain tree", {
    file <- system.file("extdata", "nextstrain.json", "minimal_v2.json", package="treeio")
    tr <- read.nextstrain.json(file)

    json <- write.nextstrain.json(tr)
    expect_type(json, "character")
    expect_match(json, '"version": "v2"')
    expect_match(json, '"title"')

    out <- tempfile(fileext = ".json")
    write.nextstrain.json(tr, out)
    tr2 <- read.nextstrain.json(out)

    expect_equal(tr@phylo$tip.label, tr2@phylo$tip.label)
    expect_equal(tr@phylo$edge.length, tr2@phylo$edge.length)
    expect_equal(tr@data$div, tr2@data$div)
    expect_equal(tr@data$num_date, tr2@data$num_date)
    expect_equal(tr@data$country, tr2@data$country)
    expect_equal(tr@info$meta$title, tr2@info$meta$title)
})

test_that("write.nextstrain.json preserves branch mutations", {
    file <- system.file("extdata", "nextstrain.json", "mutations_v2.json", package="treeio")
    tr <- read.nextstrain.json(file)
    out <- tempfile(fileext = ".json")
    write.nextstrain.json(tr, out)
    tr2 <- read.nextstrain.json(out)
    d <- as.data.frame(as_tibble(tr2))
    expect_equal(d$branch_attrs[[match("t1", d$label)]]$mutations$HA, "A1G")
    expect_equal(d$branch_attrs[[match("t1", d$label)]]$mutations$MP, "C2T")
    expect_equal(tr@phylo$edge.length, tr2@phylo$edge.length)
})

test_that("write.nextstrain.json generates colorings when meta is absent", {
    file <- system.file("extdata", "nextstrain.json", "minimal_v2.json", package="treeio")
    tr <- read.nextstrain.json(file)
    tr@info$meta <- NULL
    js <- write.nextstrain.json(tr)
    obj <- jsonlite::fromJSON(js, simplifyVector = FALSE)
    keys <- vapply(obj$meta$colorings, function(z) z$key, character(1))
    expect_true(all(c("num_date", "country", "region") %in% keys))
    types <- stats::setNames(
        vapply(obj$meta$colorings, function(z) z$type, character(1)), keys)
    expect_equal(unname(types["num_date"]), "continuous")
    expect_equal(unname(types["country"]), "categorical")
})
