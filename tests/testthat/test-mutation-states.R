test_that("mutation_states reconstructs tip alleles along branches", {
    file <- system.file("extdata", "nextstrain.json", "mutations_v2.json",
                        package = "treeio")
    tr <- read.nextstrain.json(file)
    ms <- mutation_states(tr)
    expect_s3_class(ms, "tbl_df")
    expect_equal(colnames(ms),
                 c("label", "gene", "position", "reference", "state"))
    expect_equal(nrow(ms), 3 * 5)
    expect_setequal(unique(ms$label), c("t1", "t2", "t3"))

    t1 <- ms[ms$label == "t1", ]
    expect_equal(t1$state[t1$gene == "HA" & t1$position == 1], "G")
    expect_equal(t1$state[t1$gene == "MP" & t1$position == 2], "T")

    ## inter carries G3A, so both descendants t2 and t3 inherit it
    t2 <- ms[ms$label == "t2", ]
    t3 <- ms[ms$label == "t3", ]
    expect_equal(t2$state[t2$gene == "HA" & t2$position == 3], "A")
    expect_equal(t3$state[t3$gene == "HA" & t3$position == 3], "A")
    expect_equal(t2$state[t2$gene == "HA" & t2$position == 4], "C")
    expect_equal(t3$state[t3$gene == "HA" & t3$position == 4], "T")
})

test_that("mutation_states can keep selected genes", {
    file <- system.file("extdata", "nextstrain.json", "mutations_v2.json",
                        package = "treeio")
    tr <- read.nextstrain.json(file)
    ms <- mutation_states(tr, genes = "HA")
    expect_true(all(ms$gene == "HA"))
    expect_false(any(ms$gene == "MP"))
})

test_that("mutation_states errors when branch_attrs is absent", {
    tr <- read.tree(text = "(A:1,B:1);")
    expect_error(mutation_states(tr), "treedata|tree data frame")
})

test_that("mutation_states infers reference alleles from the root-most mutation", {
    tree <- list(
        name = "root",
        node_attrs = list(div = list(value = 0)),
        children = list(
            list(name = "y", node_attrs = list(div = list(value = 1))),
            list(name = "x", node_attrs = list(div = list(value = 1)),
                 branch_attrs = list(mutations = list(nuc = list("A1G"))),
                 children = list(
                     list(name = "t1",
                          node_attrs = list(div = list(value = 2)),
                          branch_attrs = list(
                              mutations = list(nuc = list("G1A")))),
                     list(name = "t2",
                          node_attrs = list(div = list(value = 2)),
                          branch_attrs = list(
                              mutations = list(nuc = list("G1A"))))
                 ))
        )
    )
    f <- tempfile(fileext = ".json")
    on.exit(unlink(f), add = TRUE)
    writeLines(jsonlite::toJSON(list(version = "v2",
                                     meta = list(title = "t"),
                                     tree = tree),
                                auto_unbox = TRUE), f)
    tr <- read.nextstrain.json(f)
    ms <- mutation_states(tr)
    expect_true(all(ms$reference == "A"))
    expect_true(all(ms$state == "A"))
})
