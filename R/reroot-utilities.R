build_new_labels <- function(tree) {
    node2label_old <- suppressMessages(tree %>% as_tibble() %>% dplyr::select(c("node", "label")))
    if (inherits(tree, "treedata")) {
        tree <- tree@phylo
    }
    tree$tip.label <- paste0("t", seq_len(Ntip(tree)))
    tree$node.label <- paste0("n", seq_len(Nnode(tree)))
    node2label_new <- suppressMessages(tree %>% as_tibble() %>% dplyr::select(c("node", "label")))
    old_and_new <- node2label_old %>%
                   dplyr::inner_join(node2label_new, by = "node") %>%
                   dplyr::rename(old = "label.x", new = "label.y")
    return(list(tree = tree, node2old_new_lab = old_and_new))
}

build_new_tree <- function(tree, node2old_new_lab) {
    treeda <- suppressMessages(tree %>% as_tibble())
    in_map <- !is.na(treeda$label) & treeda$label %in% node2old_new_lab$new
    treeda1 <- treeda[in_map, , drop = FALSE]
    treeda2 <- treeda[!in_map, , drop = FALSE]
    if (nrow(treeda1) > 0L) {
        treeda1$label <- unlist(
            node2old_new_lab[match(treeda1$label, node2old_new_lab$new), "old"],
            use.names = FALSE
        )
    }
    treeda <- rbind(treeda1, treeda2)
    treeda[order(treeda$node), , drop = FALSE] %>% as.phylo()
}

old_new_node_mapping <- function(oldtree, newtree) {
    treelab1 <- suppressMessages(oldtree %>% as_tibble() %>% dplyr::select(c("node", "label")))
    treelab2 <- suppressMessages(newtree %>% as_tibble() %>% dplyr::select(c("node", "label")))
    treelab1 <- treelab1[!is.na(treelab1$label) & nzchar(treelab1$label), , drop = FALSE]
    treelab2 <- treelab2[!is.na(treelab2$label) & nzchar(treelab2$label), , drop = FALSE]
    dplyr::inner_join(treelab1, treelab2, by = "label") %>%
        dplyr::select(c("node.x", "node.y")) %>%
        dplyr::rename(c(old = "node.x", new = "node.y"))
}

