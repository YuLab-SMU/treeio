test_that("write.microreact writes tree and metadata upload files", {
    phy <- ape::read.tree(text = "((A:1,B:1):1,(C:1,D:1):1);")
    tr <- as.treedata(phy)
    tr@data <- tibble::tibble(
        node = 1:4,
        lat = c(0, 2, 8, 10),
        lon = c(0, 2, 8, 10),
        date = as.Date(c("2020-01-01", "2020-02-01", "2020-03-01", "2020-04-01")),
        site = c("a", "b", "c", "d")
    )
    out <- tempfile()
    res <- write.microreact(tr, out)
    expect_true(file.exists(paste0(out, ".nwk")))
    expect_true(file.exists(paste0(out, ".tsv")))

    md <- utils::read.delim(paste0(out, ".tsv"), check.names = FALSE)
    expect_equal(md$ID, phy$tip.label)
    expect_equal(md$Latitude, c(0, 2, 8, 10))
    expect_equal(md$Longitude, c(0, 2, 8, 10))
    expect_equal(md$Year, rep(2020L, 4))
    expect_equal(md$Month, 1:4)
    expect_equal(md$Day, rep(1L, 4))
    expect_true("site" %in% colnames(md))

    back <- read.microreact(paste0(out, ".nwk"), paste0(out, ".tsv"))
    expect_s4_class(back, "treedata")
    d <- as.data.frame(as_tibble(back))
    expect_equal(sort(d$label), sort(phy$tip.label))
    expect_equal(d$Latitude[match("A", d$label)], 0)
    expect_equal(d$site[match("D", d$label)], "d")
})

test_that("write.microreact accepts external metadata", {
    phy <- ape::read.tree(text = "((A:1,B:1):1,(C:1,D:1):1);")
    md <- data.frame(ID = rev(phy$tip.label),
                     lat = c(4, 3, 2, 1),
                     lon = c(40, 30, 20, 10))
    out <- tempfile()
    write.microreact(phy, out, metadata = md, lat = "lat", lon = "lon")
    tab <- utils::read.delim(paste0(out, ".tsv"), check.names = FALSE)
    expect_equal(tab$ID, phy$tip.label)
    expect_equal(tab$Latitude, c(1, 2, 3, 4))
    expect_equal(tab$Longitude, c(10, 20, 30, 40))
})
