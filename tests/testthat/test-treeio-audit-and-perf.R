context("Topology-safe merge_tree, parser edge invariants, and vectorized equivalence")

test_that("merge_tree maps internal clades accurately under rotation, polytomies, and divergent node IDs", {
    nwk1 <- "(((t1:0.1,t2:0.2):0.3,(t3:0.15,t4:0.25):0.35):0.4,(t5:0.1,t6:0.2,t7:0.3):0.5);"
    ## Identical unlabelled clade topology, but sister clades rotated in Newick order
    nwk2 <- "((t7:0.3,t5:0.1,t6:0.2):0.5,((t4:0.25,t3:0.15):0.35,(t2:0.2,t1:0.1):0.3):0.4);"
    tr1 <- ape::read.tree(text = nwk1)
    tr2 <- ape::read.tree(text = nwk2)

    clade_sig <- function(tr, nd) {
        if (nd <= ape::Ntip(tr)) return(tr$tip.label[nd])
        tips <- tidytree::offspring(tr, nd, type = "tips")
        paste(sort(tr$tip.label[tips]), collapse = ",")
    }
    sigs1 <- vapply(seq_len(getNodeNum(tr1)), function(i) clade_sig(tr1, i), character(1))
    sigs2 <- vapply(seq_len(getNodeNum(tr2)), function(i) clade_sig(tr2, i), character(1))

    n_all <- getNodeNum(tr1)
    is_tip1 <- seq_len(n_all) <= ape::Ntip(tr1)
    is_tip2 <- seq_len(n_all) <= ape::Ntip(tr2)

    td1 <- tidytree::treedata(
        phylo = tr1,
        data = tibble::tibble(node = seq_len(n_all),
                              posterior = seq_len(n_all) / 100,
                              ## Complementary column: tips annotated on td1, internal clades on td2
                              shared_tag = ifelse(is_tip1, paste0("tip:", sigs1), NA_character_))
    )
    td2 <- tidytree::treedata(
        phylo = tr2,
        data = tibble::tibble(node = seq_len(n_all),
                              expected_clade = sigs2,
                              ufboot = match(sigs2, sigs1) * 10,
                              ## Conflicting column on same nodes: must keep posterior.x & posterior.y
                              posterior = match(sigs2, sigs1) / 10,
                              shared_tag = ifelse(!is_tip2, paste0("clade:", sigs2), NA_character_))
    )

    merged <- merge_tree(td1, td2)
    df <- as.data.frame(tidytree::as_tibble(merged))
    ord <- order(df$node)
    expect_equal(df$expected_clade[ord], sigs1)
    expect_equal(df$ufboot[ord], seq_len(n_all) * 10)
    ## Complementary shared_tag coalesced into single column
    expect_true("shared_tag" %in% colnames(df))
    expect_false(any(c("shared_tag.x", "shared_tag.y") %in% colnames(df)))
    expect_equal(df$shared_tag[ord], ifelse(is_tip1, paste0("tip:", sigs1), paste0("clade:", sigs1)))
    ## Conflicting posterior preserved as posterior.x and posterior.y
    expect_true(all(c("posterior.x", "posterior.y") %in% colnames(df)))
    expect_equal(df$posterior.y[ord], seq_len(n_all) / 10)

    ## Non-isomorphic topology with same Ntip, Nnode, and tip set must reject cleanly
    tr_bad <- ape::read.tree(text = "(((t1:0.1,t3:0.2):0.3,(t2:0.15,t4:0.25):0.35):0.4,(t5:0.1,t6:0.2,t7:0.3):0.5);")
    td_bad <- tidytree::treedata(
        phylo = tr_bad,
        data = tibble::tibble(node = seq_len(getNodeNum(tr_bad)), bad_val = 1)
    )
    expect_error(merge_tree(td1, td_bad), "tree structure not identical")

    ## Duplicate tip labels must fail deterministically instead of mis-indexing
    tr_dup1 <- tr1
    tr_dup2 <- tr2
    tr_dup1$tip.label[2] <- tr_dup1$tip.label[1]
    tr_dup2$tip.label[tr_dup2$tip.label == "t2"] <- "t1"
    expect_error(
        merge_tree(tidytree::treedata(phylo = tr_dup1, data = tibble::tibble(node = 1L, a = 1)),
                   tidytree::treedata(phylo = tr_dup2, data = tibble::tibble(node = 1L, b = 2))),
        "duplicate tip labels"
    )
})

test_that("read.nhx drops phantom V1 columns and preserves quoted/NHX special characters", {
    nhx_fixture <- system.file("extdata/NHX", "ADH.nhx", package = "treeio")
    nhx_adh <- read.nhx(nhx_fixture)
    expect_false("V1" %in% colnames(nhx_adh@data))
    expect_true(all(c("node", "B", "D", "S") %in% colnames(nhx_adh@data)))

    nhx_text <- paste0(
        "(('Taxon A (strain 1, alpha)':1.2e-3[&&NHX:S=Homo sapiens:D=N:note=a=b(1)],",
        "'Taxon B'[-0.05][&&NHX:S=Pan troglodytes:B=99.5]),",
        "Taxon_C[&&NHX:S=Gorilla gorilla:B=88])[&&NHX:D=Y:B=100];"
    )
    ## Branch length before [&&NHX...], missing branch length before [&&NHX...], and negative scientific length
    nhx_edge <- paste0(
        "(('Taxon A (strain 1, alpha)':1.2e-3[&&NHX:S=Homo sapiens:D=N:note=a=b(1)],",
        "'Taxon B':-5.0e-2[&&NHX:S=Pan troglodytes:B=99.5]),",
        "Taxon_C[&&NHX:S=Gorilla gorilla:B=88])[&&NHX:D=Y:B=100];"
    )
    tf <- tempfile(fileext = ".nhx")
    on.exit(unlink(tf), add = TRUE)
    writeLines(nhx_edge, tf)

    td <- read.nhx(tf)
    expect_equal(td@phylo$tip.label, c("Taxon A (strain 1, alpha)", "Taxon B", "Taxon_C"))
    df <- as.data.frame(tidytree::as_tibble(td))
    expect_false("V1" %in% colnames(df))
    expect_equal(df$S[match("Taxon A (strain 1, alpha)", df$label)], "Homo sapiens")
    expect_equal(df$note[match("Taxon A (strain 1, alpha)", df$label)], "a=b(1)")
    expect_equal(df$B[match("Taxon B", df$label)], 99.5)
    expect_equal(df$branch.length[match("Taxon B", df$label)], -0.05, tolerance = 1e-10)
    expect_equal(df$B[df$node == ape::Ntip(td@phylo) + 1L], 100)
})

test_that("read.jplace handles 0-placement/branchless edges without temp-file leaks and drop.tip remaps placements", {
    tmp_before <- list.files(tempdir(), full.names = TRUE)
    jpf <- system.file("extdata", "sample.jplace", package = "treeio")
    jp <- read.jplace(jpf)
    tmp_after <- list.files(tempdir(), full.names = TRUE)
    expect_equal(setdiff(tmp_after, tmp_before), character(0))

    ## Clade identity of every surviving placement must remain invariant after drop.tip()
    clade_tips <- function(phy, nd) {
        if (nd <= ape::Ntip(phy)) return(phy$tip.label[nd])
        sort(phy$tip.label[tidytree::offspring(phy, nd, type = "tips")])
    }
    pl_before <- get.placements(jp, by = "all")
    dropped <- c("A", "B", "C")
    jp_sub <- drop.tip(jp, dropped)
    expect_s4_class(jp_sub, "jplace")
    pl_after <- get.placements(jp_sub, by = "all")

    ## Placements directly on dropped tips A (node 1) and B (node 2) must be removed
    expect_false(any(pl_after$node > getNodeNum(jp_sub@phylo)))
    ## Placement of AA and BB on tip M must still resolve to tip M!
    aa_after <- pl_after[pl_after$name == "AA", , drop = FALSE]
    expect_equal(nrow(aa_after), 1L)
    expect_equal(clade_tips(jp_sub@phylo, aa_after$node[1]), "M")

    ## Internal clade A,B,C,D,E reduced by A,B,C becomes D,E
    cc_internal <- pl_after[pl_after$name == "CC" & pl_after$node > ape::Ntip(jp_sub@phylo), , drop = FALSE]
    expect_equal(nrow(cc_internal), 1L)
    expect_equal(clade_tips(jp_sub@phylo, cc_internal$node[1]), c("D", "E"))

    ## @data$nplace matches best placements on surviving nodes
    best_after <- get.placements(jp_sub, by = "best")
    expect_equal(sum(jp_sub@data$nplace), nrow(best_after))

    ## Zero-placement and branchless {edge_num} jplace file
    jp_zero <- list(
        tree = "((A{0},B{1}){2},C{3}){4};",
        placements = list(),
        fields = c("edge_num", "likelihood", "like_weight_ratio", "distal_length", "pendant_length"),
        version = 3,
        metadata = list(invocation = "unit-test")
    )
    tf_jp <- tempfile(fileext = ".jplace")
    on.exit(unlink(tf_jp), add = TRUE)
    writeLines(jsonlite::toJSON(jp_zero, auto_unbox = TRUE), tf_jp)
    jp0 <- read.jplace(tf_jp)
    expect_s4_class(jp0, "jplace")
    expect_equal(nrow(get.placements(jp0, by = "all")), 0L)
    expect_equal(jp0@data$nplace, rep(0L, getNodeNum(jp0@phylo)))
    expect_equal(sort(attr(jp0@phylo, "edgeNum")$edgeNum), 0:4)
})

test_that("read.beast preserves quoted taxon names with spaces/commas and handles unannotated NEXUS trees", {
    nex <- c(
        "#NEXUS",
        "BEGIN TREES;",
        "  TRANSLATE",
        "    10 'Homo sapiens',",
        "    20 'Pan troglodytes',",
        "    30 'Gorilla, gorilla';",
        "  UTREE t1 = ((10:0.1[&rate=1.25,height_95%_HPD={0.08,0.14}],20:0.2[&rate=0.85]):0.3[&rate=1.05,height_95%_HPD={0.25,0.45}],30:0.4[&rate=0.95]);",
        "END;"
    )
    tf <- tempfile(fileext = ".tree")
    on.exit(unlink(tf), add = TRUE)
    writeLines(nex, tf)

    td <- read.beast(tf)
    expect_equal(td@phylo$tip.label, c("Homo sapiens", "Pan troglodytes", "Gorilla, gorilla"))
    df <- as.data.frame(tidytree::as_tibble(td))
    expect_true(is.numeric(df$rate))
    expect_true(is.list(df$height_0.95_HPD))
    expect_equal(df$rate[match("Homo sapiens", df$label)], 1.25)
    expect_equal(df$height_0.95_HPD[[match("Homo sapiens", df$label)]], c(0.08, 0.14))

    ## Unannotated NEXUS UTREE must return empty @data cleanly without crashing
    nex_plain <- c(
        "#NEXUS",
        "BEGIN TREES;",
        "  UTREE t1 = ((A:0.1,B:0.2):0.3,C:0.4);",
        "END;"
    )
    tf2 <- tempfile(fileext = ".tree")
    on.exit(unlink(tf2), add = TRUE)
    writeLines(nex_plain, tf2)
    td_plain <- read.beast(tf2)
    expect_s4_class(td_plain, "treedata")
    expect_equal(nrow(td_plain@data), 0L)

    ## Standard NEXUS TREE (where ape::read.nexus would strip commas) + post-branch-length [&...][&...]
    nex_tree_kw <- c(
        "#NEXUS",
        "BEGIN TREES;",
        "  TRANSLATE",
        "    1 'Homo sapiens',",
        "    2 'Gorilla, gorilla',",
        "    3 Pan_paniscus;",
        "  TREE t1 = ((1:0.1[&rate=1.2][&prob=0.95],2:0.2[&rate=0.8]):0.3[&prob=0.99],3:0.4);",
        "END;"
    )
    tf3 <- tempfile(fileext = ".nexus")
    on.exit(unlink(tf3), add = TRUE)
    writeLines(nex_tree_kw, tf3)
    td_kw <- read.beast(tf3)
    expect_equal(td_kw@phylo$tip.label, c("Homo sapiens", "Gorilla, gorilla", "Pan_paniscus"))
    tb_kw <- tidytree::as_tibble(td_kw)
    expect_equal(tb_kw$rate[match("Homo sapiens", tb_kw$label)], 1.2)
    expect_equal(tb_kw$prob[match("Homo sapiens", tb_kw$label)], 0.95)
    expect_equal(tb_kw$rate[match("Gorilla, gorilla", tb_kw$label)], 0.8)

    ## merge_tree must reject conflicting topologies even when obj2 has 0 annotation rows
    tr_cat1 <- ape::read.tree(text = "(A:1,(B:1,(C:1,D:1):1):1);")
    tr_cat2 <- ape::read.tree(text = "(C:1,(B:1,(A:1,D:1):1):1);")
    expect_error(
        merge_tree(methods::new("treedata", phylo = tr_cat1),
                   methods::new("treedata", phylo = tr_cat2)),
        "tree structure not identical"
    )
})

test_that("read.iqtree parses 3-metric SH_aLRT/aBayes/UFboot and blank internal labels without warnings", {
    tf <- tempfile(fileext = ".treefile")
    on.exit(unlink(tf), add = TRUE)
    writeLines("(((A:0.1,B:0.2)92.5/0.99/98:0.3,(C:0.1,D:0.2):0.25)85.0/0.95/91:0.4,E:0.5);", tf)

    warns <- character(0)
    td <- withCallingHandlers(
        read.iqtree(tf),
        warning = function(w) {
            warns <<- c(warns, conditionMessage(w))
            invokeRestart("muffleWarning")
        }
    )
    expect_equal(warns, character(0))
    df <- as.data.frame(td@data)
    expect_true(all(c("node", "SH_aLRT", "aBayes", "UFboot") %in% colnames(df)))
    expect_equal(df$SH_aLRT, c(NA_real_, 85.0, 92.5, NA_real_))
    expect_equal(df$aBayes, c(NA_real_, 0.95, 0.99, NA_real_))
    expect_equal(df$UFboot, c(NA_real_, 91, 98, NA_real_))
})

test_that("as.treedata.tbl_df preserves irregular list-columns and non-syntactic column names", {
    tbl <- tibble::tibble(
        parent = c(4L, 4L, 5L, 5L, 5L),
        node = c(1L, 2L, 3L, 4L, 5L),
        branch.length = c(0.1, 0.2, 0.3, 0.4, 0.0),
        label = c("tip1", "tip2", "tip3", NA_character_, NA_character_),
        `95%_HPD` = list(c(0.05, 0.15), NULL, c(0.2, 0.4), c(0.3, 0.5, 0.6), NULL)
    )
    td <- as.treedata(tbl)
    expect_s4_class(td, "treedata")
    expect_null(td@phylo$node.label)
    expect_equal(td@phylo$tip.label, c("tip1", "tip2", "tip3"))
    expect_true("95%_HPD" %in% colnames(td@extraInfo))
    expect_true(is.list(td@extraInfo[["95%_HPD"]]))
    tb_out <- tidytree::as_tibble(td)
    expect_equal(tb_out[["95%_HPD"]][[match("tip1", tb_out$label)]], c(0.05, 0.15))
})

test_that("spt.igraph filters unreachable vertices without C warnings", {
    g <- igraph::make_empty_graph(6, directed = TRUE)
    g <- igraph::add_edges(g, c(1, 2, 1, 3, 2, 4))
    ## Vertices 5 and 6 are disconnected from vertex 1
    warns <- character(0)
    tr <- withCallingHandlers(
        spt(g, from = 1, to = igraph::V(g)),
        warning = function(w) {
            warns <<- c(warns, conditionMessage(w))
            invokeRestart("muffleWarning")
        }
    )
    expect_equal(warns, character(0))
    expect_s3_class(tr, "phylo")
    expect_equal(ape::Ntip(tr), 2L)
})

test_that("read.nextstrain.json handles deep >1200-level trees without C-stack overflow and mutation_states matches exact allele states", {
    ## Build a 1,300-level deep caterpillar Auspice v2 JSON string iteratively
    depth <- 1300L
    open_parts <- character(depth - 1L)
    for (lvl in seq_len(depth - 1L)) {
        mut_node <- if (lvl == 1L) ",\"branch_attrs\":{\"mutations\":{\"nuc\":[\"T5C\"]}}" else ""
        mut_tip <- if (lvl %% 200L == 0L) ",\"branch_attrs\":{\"mutations\":{\"nuc\":[\"G30A\"]}}" else ""
        open_parts[lvl] <- sprintf(
            "{\"name\":\"NODE_%04d\",\"node_attrs\":{\"div\":{\"value\":%d}}%s,\"children\":[{\"name\":\"tip_%04d\",\"node_attrs\":{\"div\":{\"value\":%d}}%s},",
            lvl, lvl - 1L, mut_node, lvl, lvl, mut_tip
        )
    }
    core <- sprintf(
        paste0(
            "{\"name\":\"NODE_%04d\",\"node_attrs\":{\"div\":{\"value\":%d}},",
            "\"branch_attrs\":{\"mutations\":{\"nuc\":[\"C20T\"]}},\"children\":[",
            "{\"name\":\"tip_deep_a\",\"node_attrs\":{\"div\":{\"value\":%d},\"clade_membership\":{\"value\":\"C1\"}},",
            "\"branch_attrs\":{\"mutations\":{\"nuc\":[\"A10G\"],\"S\":[\"D614G\"]}}},",
            "{\"name\":\"tip_deep_b\",\"node_attrs\":{\"div\":{\"value\":%d},\"clade_membership\":{\"value\":\"C2\"}}}]}"
        ),
        depth, depth - 1L, depth + 1L, depth + 1L
    )
    close_parts <- paste(rep.int("]}", depth - 1L), collapse = "")
    json_txt <- paste0("{\"version\":\"v2\",\"meta\":{\"title\":\"deep-chain\"},\"tree\":",
                       paste(open_parts, collapse = ""), core, close_parts, "}")
    tf <- tempfile(fileext = ".json")
    on.exit(unlink(tf), add = TRUE)
    writeLines(json_txt, tf)

    td <- read.nextstrain.json(tf)
    expect_s4_class(td, "treedata")
    expect_equal(ape::Ntip(td@phylo), depth + 1L)
    expect_true(is.numeric(tidytree::as_tibble(td)$div))

    ms <- mutation_states(td)
    ms_a <- ms[ms$label == "tip_deep_a", , drop = FALSE]
    expect_equal(ms_a$state[ms_a$gene == "nuc" & ms_a$position == 5L], "C")
    expect_equal(ms_a$state[ms_a$gene == "nuc" & ms_a$position == 10L], "G")
    expect_equal(ms_a$state[ms_a$gene == "nuc" & ms_a$position == 20L], "T")
    expect_equal(ms_a$state[ms_a$gene == "S" & ms_a$position == 614L], "G")

    ms_b <- ms[ms$label == "tip_deep_b", , drop = FALSE]
    expect_equal(ms_b$state[ms_b$gene == "nuc" & ms_b$position == 10L], "A")
    expect_equal(ms_b$state[ms_b$gene == "nuc" & ms_b$position == 20L], "T")
})
