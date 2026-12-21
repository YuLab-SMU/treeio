context("as.treedata for hclust-like objects and decision trees")

test_that("as.treedata converts hclust and dendrogram objects", {
    hc <- stats::hclust(stats::dist(USArrests), "ave")
    td <- as.treedata(hc)
    expect_true(is(td, "treedata"))
    expect_equal(attr(td@phylo, "bl_scale"), "hclust_height")
    expect_equal(td@phylo$edge.length, ape::as.phylo(hc)$edge.length * 2)
    expect_false(is.null(attr(td@phylo, "tip.edge.len")))

    td0 <- as.treedata(hc, hang = 0)
    expect_null(attr(td0@phylo, "tip.edge.len"))

    td_d <- as.treedata(stats::as.dendrogram(hc))
    expect_equal(td_d@phylo$edge, td@phylo$edge)
    expect_equal(td_d@phylo$edge.length, td@phylo$edge.length)
})

test_that("as.treedata converts rpart trees", {
    skip_if_not_installed("rpart")
    fit <- rpart::rpart(Species ~ ., data = iris,
                        control = rpart::rpart.control(cp = 0.2))
    td <- as.treedata(fit)
    expect_true(is(td, "treedata"))
    cols <- c("rpart_node", "split", "split_label", "prediction",
              "n", "deviance")
    expect_true(all(cols %in% names(td@data)))
    expect_true(all(cols %in% names(as_tibble(td))))
    expect_equal(td@data$n[match(as.integer(rownames(fit$frame)),
                                 td@data$rpart_node)],
                 fit$frame$n)
    expect_true(all(grepl("n=", td@phylo$tip.label)))
    expect_true(any(grepl(":", td@phylo$node.label)))
})

test_that("as.treedata converts partykit trees", {
    skip_if_not_installed("partykit")
    fit <- partykit::ctree(Species ~ ., data = iris)
    td <- as.treedata(fit)
    expect_true(is(td, "treedata"))
    expect_true(all(c("party_node", "split", "split_label", "prediction",
                      "n") %in% names(td@data)))
    expect_equal(nrow(td@data), nrow(td@phylo$edge) + 1)
    expect_true(all(grepl("n=", td@phylo$tip.label)))
})

test_that("survival responses are detected and party tip labels are formatted", {
    surv <- structure(c(1, 2, 3), class = "Surv")
    expect_true(treeio:::.has_surv_response(list(time = 1:3, status = surv)))
    expect_false(treeio:::.has_surv_response(list(x = 1:3)))

    lab <- treeio:::.party_tip_label(c(NA, 4.95, "1.0..2.0"), c(3, 4, 5))
    expect_equal(lab, c("n=3", "4.95 (n=4)", "1.0..2.0 (n=5)"))
})
