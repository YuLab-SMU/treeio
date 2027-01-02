context("extended Newick (eNewick) I/O for tidynetwork")

.enewick_example <- paste0(
    "(((t2:0.57263,t6:0.10292)#H9:0.67757,t5:0.89982):0.45333,",
    "(t3:0.04206,(t1:0.9545,t4:0.88954):0.32792):0.24609,",
    "#H9:1.1309);"
)

.explicit_net_with_gamma <- function() {
    nodes <- tibble::tibble(
        node = 1:7,
        label = c("a", "b", "c", "d", "#H5", NA, "r"),
        isTip = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE),
        is_hybrid = c(FALSE, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE)
    )
    edges <- tibble::tibble(
        from = c(7L, 7L, 5L, 5L, 6L, 6L, 6L),
        to = c(5L, 6L, 1L, 2L, 3L, 4L, 5L),
        length = c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7),
        gamma = c(0.8, NA, NA, NA, NA, NA, 0.2),
        edge_type = c("hybrid_major", "tree", "tree", "tree",
                      "tree", "tree", "hybrid_minor")
    )
    tidytree::tidynetwork(nodes, edges)
}

test_that("read_enewick parses a standard eNewick with a repeated hybrid label", {
    net <- read_enewick(text = .enewick_example)

    expect_s3_class(net, "tidynetwork")
    expect_identical(net$type, "explicit")
    expect_true(net$rooted)
    expect_true(net$directed)
    expect_equal(Ntip(net), 6L)

    ## exactly one hybrid node, carrying the #H9 label
    hyb <- net$nodes[net$nodes$is_hybrid, , drop = FALSE]
    expect_equal(nrow(hyb), 1L)
    expect_identical(hyb$label, "#H9")

    ## the hybrid has one major and one minor incoming edge
    inc <- net$edges[net$edges$to == hyb$node, , drop = FALSE]
    expect_equal(nrow(inc), 2L)
    expect_equal(sum(inc$edge_type == "hybrid_major"), 1L)
    expect_equal(sum(inc$edge_type == "hybrid_minor"), 1L)

    ## tip labels and branch lengths
    tips <- net$nodes[net$nodes$isTip, , drop = FALSE]
    expect_setequal(tips$label, c("t1", "t2", "t3", "t4", "t5", "t6"))
    len_of_tip <- function(lbl) {
        v <- tips$node[tips$label == lbl]
        net$edges$length[net$edges$to == v]
    }
    expect_equal(len_of_tip("t2"), 0.57263)
    expect_equal(len_of_tip("t6"), 0.10292)
    expect_equal(len_of_tip("t5"), 0.89982)
    expect_equal(len_of_tip("t3"), 0.04206)

    ## major edge length is the length on the (t2,t6) clade branch
    expect_equal(inc$length[inc$edge_type == "hybrid_major"], 0.67757)

    ## the constructed object is a valid tidynetwork
    expect_silent(tidytree::tidynetwork(
        net$nodes, net$edges, type = "explicit",
        rooted = TRUE, directed = TRUE))
})

test_that("read_enewick reads a plain Newick tree with zero hybrids", {
    net <- read_enewick(text = "((a:1,b:2):3,(c:4,d:5):6);")

    expect_s3_class(net, "tidynetwork")
    expect_identical(net$type, "explicit")
    expect_equal(Ntip(net), 4L)
    expect_equal(sum(net$nodes$is_hybrid), 0L)
    expect_true(all(net$edges$edge_type == "tree"))
    expect_setequal(net$nodes$label[net$nodes$isTip], c("a", "b", "c", "d"))
    expect_equal(sort(net$edges$length), c(1, 2, 3, 4, 5, 6))
    expect_silent(tidytree::tidynetwork(
        net$nodes, net$edges, type = "explicit",
        rooted = TRUE, directed = TRUE))
})

test_that("read_enewick(text = write_enewick(net)) round-trips with gamma", {
    net <- .explicit_net_with_gamma()
    txt <- write_enewick(net)

    expect_type(txt, "character")
    expect_match(txt, "#H5")
    expect_match(txt, "gamma", fixed = TRUE)

    net2 <- read_enewick(text = txt)

    expect_s3_class(net2, "tidynetwork")
    expect_identical(net2$type, "explicit")
    expect_equal(Ntip(net2), Ntip(net))
    expect_equal(sum(net2$nodes$is_hybrid), 1L)
    expect_setequal(net2$nodes$label[net2$nodes$isTip],
                    c("a", "b", "c", "d"))

    ## branch lengths preserved
    expect_equal(sort(net2$edges$length), sort(net$edges$length))

    ## gamma preserved on both hybrid incoming edges
    g <- net2$edges$gamma[!is.na(net2$edges$gamma)]
    expect_setequal(round(g, 6), c(0.2, 0.8))
    expect_equal(
        sort(net2$edges$gamma[net2$edges$edge_type == "hybrid_major"]), 0.8)
    expect_equal(
        sort(net2$edges$gamma[net2$edges$edge_type == "hybrid_minor"]), 0.2)

    expect_silent(tidytree::tidynetwork(
        net2$nodes, net2$edges, type = "explicit",
        rooted = TRUE, directed = TRUE))
})

test_that("write_enewick reads and writes files via tempfile", {
    net <- read_enewick(text = .enewick_example)
    txt <- write_enewick(net)

    out <- tempfile(fileext = ".newick")
    on.exit(unlink(out), add = TRUE)
    write_enewick(net, file = out)
    expect_true(file.exists(out))
    expect_identical(paste(readLines(out, warn = FALSE), collapse = ""), txt)

    net2 <- read_enewick(file = out)
    expect_equal(Ntip(net2), Ntip(net))
    expect_equal(sum(net2$nodes$is_hybrid), 1L)
})

test_that("malformed eNewick input produces an error", {
    expect_error(read_enewick(text = "((a,b);"), "eNewick")
    expect_error(read_enewick(text = "#H9:1.0;"), "eNewick")
    expect_error(read_enewick(text = c("(a,b);", "(c,d);")), "text")
    expect_error(read_enewick(file = tempfile()), "file")
})

test_that("write_enewick rejects split networks and non-network input", {
    nodes <- tibble::tibble(node = 1:3, label = c("a", "b", NA))
    edges <- tibble::tibble(from = c(3L, 3L), to = c(1L, 2L),
                            length = c(1, 2), split_id = c(1L, 1L))
    split <- tidytree::tidynetwork(
        nodes, edges, type = "split", rooted = FALSE,
        directed = FALSE, splits = list(c(1L, 2L)))

    expect_error(write_enewick(split), "explicit")
    expect_error(write_enewick("not a network"), "tidynetwork")
})

test_that("eNewick output is consistent with ape::evonet conversion", {
    skip_if_not_installed("ape")

    set.seed(42)
    ev <- ape::evonet(ape::rtree(6), from = 7, to = 9)
    net <- as.tidynetwork(ev)

    txt <- write_enewick(net)
    net2 <- read_enewick(text = txt)

    expect_equal(Ntip(net2), Ntip(net))
    expect_equal(sum(net2$nodes$is_hybrid), sum(net$nodes$is_hybrid))
    expect_setequal(net2$nodes$label[net2$nodes$isTip], ev$tip.label)

    ## ape itself can parse the topology back (annotations are ignored)
    ev2 <- ape::read.evonet(text = txt)
    expect_equal(ape::Ntip(ev2), ape::Ntip(ev))
    expect_equal(nrow(ev2$reticulation), nrow(ev$reticulation))
})

test_that("write_enewick quotes labels that need quoting and round-trips them", {
    net <- read_enewick(text = "('a[1]':1,'a,b':2,'c d':3);")
    txt <- write_enewick(net)
    expect_match(txt, "'a\\[1\\]'")
    net2 <- read_enewick(text = txt)
    expect_setequal(net2$nodes$label[net2$nodes$isTip],
                    c("a[1]", "a,b", "c d"))
})

test_that("only an exact gamma annotation is taken as gamma", {
    net <- read_enewick(text = "(a:1[&notgamma=0.4],b:2[&non_gamma=0.3]);")
    expect_true(all(is.na(net$edges$gamma)))
    net2 <- read_enewick(text = "(a:1[&gamma=0.4],b:2);")
    expect_equal(net2$edges$gamma[net2$nodes$label[net2$edges$to] == "a"], 0.4)
})

test_that("malformed eNewick input is rejected", {
    expect_error(read_enewick(text = "(a,,b);"), "eNewick")
    expect_error(read_enewick(text = "();"), "eNewick")
    expect_error(read_enewick(text = "(a,);"), "eNewick")
    expect_error(read_enewick(text = "(a:1:2,b);"), "eNewick")
    expect_error(read_enewick(text = "(a:,b);"), "eNewick")
    expect_error(read_enewick(text = "a:abc;"), "eNewick")
    expect_error(read_enewick(text = "(a,b);(c,d);"), "eNewick")
    expect_error(read_enewick(text = "(a,b));"), "eNewick")
    expect_error(read_enewick(text = "not newick"), "eNewick")
})

test_that("hybrid tips and non-# hybrid labels round-trip", {
    nodes <- tibble::tibble(
        node = 1:5,
        label = c("a", "h", "p1", "p2", "root"),
        isTip = c(TRUE, TRUE, FALSE, FALSE, FALSE),
        is_hybrid = c(FALSE, TRUE, FALSE, FALSE, FALSE))
    edges <- tibble::tibble(
        from = c(5L, 5L, 3L, 3L, 4L),
        to = c(3L, 4L, 1L, 2L, 2L),
        length = c(1, 1, 1, 1, 1),
        gamma = c(NA, NA, NA, 0.7, 0.3),
        edge_type = c("tree", "tree", "tree",
                      "hybrid_major", "hybrid_minor"))
    net <- tidytree::tidynetwork(nodes, edges, type = "explicit",
                                 rooted = TRUE, directed = TRUE)
    net2 <- read_enewick(text = write_enewick(net))
    expect_equal(Ntip(net2), 2L)
    expect_equal(sum(net2$nodes$is_hybrid), 1L)
    expect_setequal(net2$nodes$label, c("a", "h", "p1", "p2", "root"))
    expect_equal(sort(net2$edges$gamma[!is.na(net2$edges$gamma)]),
                 c(0.3, 0.7))
})
