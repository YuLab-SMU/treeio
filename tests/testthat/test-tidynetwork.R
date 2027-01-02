context("tidynetwork conversions")

test_that("evonet round-trips through tidynetwork", {
    skip_if_not_installed("ape")

    set.seed(123)
    tr <- ape::rtree(6)
    ev <- ape::evonet(tr, from = 7, to = 9)

    net <- as.tidynetwork(ev)
    expect_s3_class(net, "tidynetwork")
    expect_equal(net$type, "explicit")
    expect_true(any(net$nodes$is_hybrid))
    expect_equal(Ntip(net), 6)

    ev2 <- as.evonet(net)
    expect_s3_class(ev2, "evonet")
    expect_equal(ev2$edge, ev$edge)
    expect_equal(unname(ev2$reticulation), unname(ev$reticulation))
    expect_equal(ev2$tip.label, ev$tip.label)
    expect_equal(ev2$Nnode, ev$Nnode)
    expect_equal(ev2$edge.length, ev$edge.length)
})

test_that("networx round-trips through tidynetwork", {
    skip_if_not_installed("phangorn")

    set.seed(1)
    d <- stats::dist(matrix(rnorm(40), nrow = 8))
    nn <- phangorn::neighborNet(d)

    net <- as.tidynetwork(nn)
    expect_s3_class(net, "tidynetwork")
    expect_equal(net$type, "split")
    expect_false(net$rooted)
    expect_false(net$directed)
    expect_equal(Ntip(net), 8)
    expect_equal(net$splits, nn$splits)

    nn2 <- phangorn::as.networx(net)
    expect_s3_class(nn2, "networx")
    expect_equal(nn2$edge, nn$edge)
    expect_equal(nn2$edge.length, nn$edge.length)
    expect_equal(nn2$splitIndex, nn$splitIndex)
    expect_equal(nn2$splits, nn$splits)
    expect_equal(nn2$tip.label, nn$tip.label)
    expect_equal(nn2$Nnode, nn$Nnode)
})

test_that("network conversions reject the wrong network type", {
    skip_if_not_installed("ape")
    skip_if_not_installed("phangorn")

    set.seed(123)
    ev <- ape::evonet(ape::rtree(6), from = 7, to = 9)
    net <- as.tidynetwork(ev)

    expect_error(phangorn::as.networx(net), "split")
})

test_that("as.evonet leaves unlabelled internal nodes empty rather than NA", {
    skip_if_not_installed("ape")
    txt <- "(((t2:0.57,t6:0.10)#H9:0.68,t5:0.90):0.45,#H9:1.13);"
    net <- read_enewick(text = txt)
    ev <- as.evonet(net)
    expect_false(any(is.na(ev$node.label)))
    out <- ape::write.evonet(ev)
    expect_false(grepl("\\bNA\\b", out))
    ev2 <- ape::read.evonet(text = out)
    expect_false("NA" %in% ev2$node.label)
})

test_that("as.tidynetwork and as.evonet are re-exported", {
    expect_true("as.tidynetwork" %in% getNamespaceExports("treeio"))
    expect_true("as.evonet" %in% getNamespaceExports("treeio"))
})
