#' @title read.nextstrain.json
#' @param x the json tree file of auspice from nextstrain.
#' @param branch.length the node attribute used to derive branch lengths.
#'   "div" (default) uses the divergence (number of mutations) and reproduces
#'   the branching distances; "num_date" uses the decimal sampling year and
#'   gives a time-scaled tree. If the requested attribute is absent, the other
#'   one is used when it is available.
#' @return treedata object
#' @export
#' @author Shuangbin Xu
#' @examples
#' file1 <- system.file("extdata/nextstrain.json", "minimal_v2.json", package="treeio") 
#' tr <- read.nextstrain.json(file1)
#' tr
#' tr_time <- read.nextstrain.json(file1, branch.length = "num_date")
read.nextstrain.json <- function(x, branch.length = c("div", "num_date")) {
    branch.length <- match.arg(branch.length)
    js <- jsonlite::read_json(x)
    if (is.list(js) && all(c('meta', 'tree') %in% names(js))){
        meta <- js$meta
        tree <- js$tree
        version <- js$version
    }else{
        meta <- NULL
        tree <- js
        version <- NULL
    }
    dt <- parser_children(tree)

    ## prefer the requested attribute, but fall back to the other one when
    ## the requested attribute is missing (or has missing values) on nodes
    metric <- NULL
    candidates <- unique(c(branch.length,
                           setdiff(c("div", "num_date"), branch.length)))
    for (cand in candidates) {
        if (!cand %in% colnames(dt)) next
        v <- suppressWarnings(as.numeric(dt[[cand]]))
        if (all(!is.na(v))) {
            metric <- v
            break
        }
    }
    if (is.null(metric)) {
        available <- candidates[candidates %in% colnames(dt)]
        if (!length(available)) {
            stop("the JSON tree has neither a `div` nor a `num_date` node attribute")
        }
        metric <- suppressWarnings(as.numeric(dt[[available[1L]]]))
        warning("the `", available[1L], "` node attribute is missing on ",
                sum(is.na(metric)), " node(s); branch lengths will be NA there",
                call. = FALSE)
    }

    parent.index <- match(dt$parentID, dt$NodeID)
    dt$branch.length <- metric - metric[parent.index]
    dt$branch.length[dt$NodeID == dt$parentID] <- 0

    rmclnm <- c("parentID", "NodeID", "branch.length")
    edgedf <- dt[, rmclnm]
    dd <- as.phylo(edgedf, "branch.length")

    dt$label <- as.character(dt$NodeID)
    dt <- dt[, !colnames(dt) %in% rmclnm, drop=FALSE]
    dd <- dd |> tidytree::as_tibble() |> dplyr::full_join(dt, by='label')
    if ("name" %in% colnames(dd)){
        dd$label <- dd$name
        dd$name <- NULL
    }

    ## branch_attrs is only meaningful when at least one node has some;
    ## dropping it otherwise keeps the metadata table of plain trees unchanged
    if ("branch_attrs" %in% colnames(dd)) {
        empty <- vapply(dd$branch_attrs, function(z) is.null(z) || length(z) == 0, logical(1))
        if (all(empty)) {
            dd$branch_attrs <- NULL
        }
    }

    tr <- dd |> as.treedata()
    if (!is.null(meta)) {
        tr@info$meta <- meta
    }
    if (!is.null(version)) {
        tr@info$version <- version
    }
    return(tr)
}

parser_children <- function(x) {
    id <- new.env(parent = emptyenv())
    id$id <- 0L
    id$data <- list()

    walk <- function(node, parent) {
        id$id <- id$id + 1L
        nid <- id$id
        kids <- node$children
        is_tip <- is.null(kids) || length(kids) == 0
        id$data[[nid]] <- extract_node_attrs(node, id = nid, isTip = is_tip, parent = parent)
        if (!is_tip) {
            for (child in kids) {
                walk(child, nid)
            }
        }
    }
    walk(x, 1L)

    .bind_node_rows(id$data)
}

## bind per-node attribute tibbles; if the same attribute has incompatible
## types across nodes (e.g. a numeric value in one node and a character value
## in another) fall back to character for that non-list column
.bind_node_rows <- function(rows) {
    if (!length(rows)) return(tibble::tibble())
    if (length(rows) == 1L) return(rows[[1L]])
    all_cols <- unique(unlist(lapply(rows, names), use.names = FALSE))
    list_cols <- all_cols[vapply(all_cols, function(cl) {
        any(vapply(rows, function(r) is.list(r[[cl]]), logical(1)))
    }, logical(1))]
    rows <- lapply(rows, function(r) {
        miss <- setdiff(all_cols, names(r))
        for (m in miss) {
            if (m %in% list_cols) {
                r[[m]] <- list(NULL)
            } else {
                r[[m]] <- NA
            }
        }
        r[all_cols]
    })
    out <- tryCatch(dplyr::bind_rows(rows), error = function(e) NULL)
    if (!is.null(out)) return(out)
    rows <- lapply(rows, function(r) {
        for (nm in names(r)) {
            if (nm %in% list_cols) next
            r[[nm]] <- as.character(r[[nm]])
        }
        r
    })
    dplyr::bind_rows(rows)
}

extract_node_attrs <- function(x, id, isTip, parent){
    raw_attrs <- NULL
    if ('node_attrs' %in% names(x)){
        raw_attrs <- x[['node_attrs']]
    }else if('attr' %in% names(x)){
        raw_attrs <- x[['attr']]
    }
    res <- build_node_attrs(raw_attrs)
    if (nrow(res) == 0) {
        res <- tibble::tibble(.dummy = NA)
    }
    if ('name' %in% names(x)){
        res$name <- as.character(x[['name']])
    }else if('strain' %in% names(x)){
        res$name <- as.character(x[['strain']])
    }
    res$parentID <- parent
    res$NodeID <- id
    res$isTip <- isTip
    res$branch_attrs <- list(clean_branch_attrs(x[['branch_attrs']]))
    res$node_attrs <- list(if (is.null(raw_attrs) || length(raw_attrs) == 0)
                               NULL else raw_attrs)
    if ('.dummy' %in% colnames(res)) {
        res$.dummy <- NULL
    }
    return(res)
}

build_node_attrs <- function(x){
    if (!is.list(x) || length(x) == 0) {
        return(tibble::tibble())
    }
    nms <- names(x)
    if (is.null(nms)) {
        return(tibble::tibble())
    }
    keep <- nzchar(nms)
    if (!any(keep)) {
        return(tibble::tibble())
    }
    x <- x[keep]
    nms <- nms[keep]
    ## each top-level attribute becomes one column holding the scalar
    ## `value` (v2) or the value itself (v1); nested fields stay in the
    ## raw `node_attrs` list column
    cols <- vector("list", length(x))
    names(cols) <- nms
    for (j in seq_along(x)) {
        v <- x[[j]]
        if (is.list(v) && "value" %in% names(v)) {
            val <- v[["value"]]
            if (is.list(val)) val <- unlist(val, use.names = FALSE)
        } else if (is.list(v)) {
            val <- NA
        } else {
            val <- v
        }
        if (length(val) == 1L && is.atomic(val)) {
            cols[[j]] <- val
        } else {
            cols[[j]] <- NA
        }
    }
    tibble::as_tibble(cols)
}

clean_branch_attrs <- function(ba) {
    if (is.null(ba) || length(ba) == 0) {
        return(NULL)
    }
    if (is.list(ba$mutations)) {
        ba$mutations <- lapply(ba$mutations, function(z) as.character(unlist(z)))
        ba$mutations <- ba$mutations[vapply(ba$mutations, length, integer(1)) > 0]
        if (length(ba$mutations) == 0) {
            ba$mutations <- NULL
        }
    }
    if (length(ba) == 0) {
        return(NULL)
    }
    ba
}


#' @title write.nextstrain.json
#' @param x a treedata object, or a phylo object.
#' @param file output file name. If "" the JSON string is returned.
#' @param meta optional list of Auspice metadata. Defaults to the metadata
#'   read from a Nextstrain JSON file (x@info$meta), or a minimal metadata
#'   block when none is available. Missing fields are completed
#'   automatically: `colorings` from the node attributes, `filters` from
#'   categorical attributes, `panels` from the available data,
#'   `display_defaults` from the attributes, and `geo_resolutions` from
#'   latitude/longitude columns when present.
#' @return invisibly the output file name, or the JSON string when file = "".
#' @export
#' @examples
#' file1 <- system.file("extdata", "nextstrain.json", "minimal_v2.json", package="treeio")
#' tr <- read.nextstrain.json(file1)
#' write.nextstrain.json(tr)
write.nextstrain.json <- function(x, file = "", meta = NULL) {
    if (inherits(x, "phylo")) {
        x <- as.treedata(x)
    }
    if (!inherits(x, "treedata")) {
        stop("`x` should be a treedata object")
    }

    d <- as.data.frame(tidytree::as_tibble(x))
    if (!all(c("node", "parent") %in% colnames(d))) {
        stop("the treedata object does not contain node and parent columns")
    }
    root <- d$node[is.na(d$parent) | d$parent == d$node | !d$parent %in% d$node]
    if (length(root) != 1) {
        stop("cannot find a single root node")
    }
    root <- root[1]

    par <- d$parent
    par[is.na(par) | par == d$node] <- NA
    kids <- split(seq_len(nrow(d)), par)
    root.index <- match(root, d$node)

    ## divergence values are cumulative branch lengths, as in Auspice JSON
    if (!"div" %in% colnames(d)) {
        d$div <- NA_real_
    }
    if (anyNA(d$div)) {
        if (is.na(d$div[root.index])) d$div[root.index] <- 0
        bl <- if ("branch.length" %in% colnames(d)) d$branch.length
              else rep(0, nrow(d))
        bl[is.na(bl)] <- 0
        queue <- root.index
        while (length(queue)) {
            i <- queue[1]
            queue <- queue[-1]
            children <- kids[[as.character(d$node[i])]]
            if (is.null(children)) next
            for (j in children) {
                if (is.na(d$div[j])) d$div[j] <- d$div[i] + bl[j]
                queue <- c(queue, j)
            }
        }
        d$div[is.na(d$div)] <- 0
    }

    structural <- c("node", "parent", "branch.length", "label", "isTip",
                    "x", "y", "branch", "angle", ".panel", "branch_attrs",
                    "mutations", "node_attrs")
    attr_cols <- setdiff(colnames(d), structural)
    attr_cols <- attr_cols[!vapply(d[attr_cols], is.list, logical(1))]

    protect_mutations <- function(ba) {
        if (is.null(ba) || is.null(ba$mutations)) return(ba)
        mut <- ba$mutations
        if (is.list(mut)) {
            nm <- names(mut)
            if (is.null(nm) || all(!nzchar(nm))) {
                ## v1 flat array of mutations
                ba$mutations <- I(as.character(unlist(mut, use.names = FALSE)))
            } else {
                ## v2 gene dictionary of mutation arrays
                ba$mutations <- lapply(mut, function(z)
                    I(as.character(unlist(z, use.names = FALSE))))
            }
        } else {
            ba$mutations <- I(as.character(mut))
        }
        ba
    }

    build_node <- function(i) {
        name <- d$label[i]
        if (is.na(name) || !nzchar(as.character(name))) {
            name <- paste0("NODE_", sprintf("%07d", d$node[i] - 1L))
        }
        attrs <- list()
        ## start from the raw node_attrs read from JSON so nested fields
        ## (e.g. num_date.confidence) survive the round-trip
        if ("node_attrs" %in% colnames(d) && is.list(d$node_attrs)) {
            raw <- d$node_attrs[[i]]
            if (is.list(raw) && length(raw)) {
                for (nm in names(raw)) {
                    rv <- raw[[nm]]
                    if (!is.null(rv)) attrs[[nm]] <- rv
                }
            }
        }
        for (col in attr_cols) {
            v <- d[[col]][i]
            if (length(v) == 0 || is.na(v)) next
            if (is.factor(v)) v <- as.character(v)
            if (is.list(attrs[[col]])) {
                attrs[[col]][["value"]] <- v
            } else {
                attrs[[col]] <- list(value = v)
            }
        }
        if (!length(attrs)) attrs <- structure(list(), names = character(0))
        res <- list(name = name, node_attrs = attrs)

        ba <- NULL
        if ("branch_attrs" %in% colnames(d) && is.list(d$branch_attrs)) {
            ba <- d$branch_attrs[[i]]
            if (length(ba) == 0) ba <- NULL
        }
        if ("mutations" %in% colnames(d) && is.list(d$mutations) &&
            length(d$mutations[[i]])) {
            if (is.null(ba)) ba <- list()
            ba$mutations <- d$mutations[[i]]
        }
        if (!is.null(ba)) {
            res$branch_attrs <- protect_mutations(ba)
        }

        children <- kids[[as.character(d$node[i])]]
        if (length(children)) {
            res$children <- lapply(children, build_node)
        }
        res
    }

    if (is.null(meta)) {
        meta <- x@info$meta
    }
    meta <- .complete_nextstrain_meta(meta, d, attr_cols)

    obj <- list(version = "v2",
                meta = meta,
                tree = build_node(root.index))
    json <- jsonlite::toJSON(obj, auto_unbox = TRUE, pretty = TRUE, digits = NA,
                             null = "null", na = "null")
    if (nzchar(file)) {
        writeLines(json, file)
        return(invisible(file))
    }
    return(as.character(json))
}

.nextstrain_colorings <- function(d, cols) {
    cols <- cols[vapply(d[cols], function(x) !is.list(x), logical(1))]
    lapply(cols, function(col) {
        v <- d[[col]]
        type <- if (is.numeric(v) || inherits(v, "Date") ||
                    inherits(v, "POSIXt")) {
            "continuous"
        } else {
            "categorical"
        }
        list(key = col, title = col, type = type)
    })
}

.protect_json_array <- function(x) {
    if (is.null(x) || is.list(x)) return(x)
    I(x)
}

.normalize_colorings <- function(cols) {
    if (is.data.frame(cols)) {
        return(lapply(seq_len(nrow(cols)), function(i) as.list(cols[i, , drop = FALSE])))
    }
    if (is.character(cols)) {
        return(lapply(cols, function(col) {
            list(key = col, title = col, type = "categorical")
        }))
    }
    cols
}

.nextstrain_filters <- function(d, cols) {
    cols <- cols[vapply(d[cols], function(x) {
        is.character(x) || is.factor(x) || is.logical(x)
    }, logical(1))]
    as.character(cols)
}

.nextstrain_geo_resolutions <- function(d, cols) {
    nms <- tolower(names(d))
    find_col <- function(candidates) {
        hit <- which(nms %in% candidates)
        if (length(hit)) hit[1] else NA_integer_
    }
    lat_i <- find_col(c("latitude", "lat"))
    lon_i <- find_col(c("longitude", "lon", "long", "lng"))
    if (is.na(lat_i) || is.na(lon_i)) return(list())
    geo_candidates <- c("region", "country", "division", "location",
                        "place", "city", "state", "province", "county",
                        "admin1", "continent", "subregion", "locality",
                        "municipality")
    geo_cols <- cols[tolower(cols) %in% geo_candidates]
    if (!length(geo_cols)) return(list())
    lat <- suppressWarnings(as.numeric(d[[lat_i]]))
    lon <- suppressWarnings(as.numeric(d[[lon_i]]))
    res <- list()
    for (col in geo_cols) {
        vals <- d[[col]]
        keep <- !is.na(vals) & !is.na(lat) & !is.na(lon)
        if (!any(keep)) next
        tab <- data.frame(name = as.character(vals[keep]),
                          lat = lat[keep], lon = lon[keep],
                          stringsAsFactors = FALSE)
        agg <- stats::aggregate(cbind(lat, lon) ~ name, data = tab,
                                FUN = stats::median)
        agg <- agg[order(agg$name), , drop = FALSE]
        demes <- stats::setNames(
            lapply(seq_len(nrow(agg)), function(i) {
                list(latitude = agg$lat[i], longitude = agg$lon[i])
            }), agg$name)
        res[[length(res) + 1L]] <- list(key = col, demes = demes)
    }
    res
}

.nextstrain_panels <- function(d, cols, geo_resolutions) {
    panels <- "tree"
    if (any(tolower(cols) %in% c("num_date", "date")) ||
        "num_date" %in% names(d)) {
        panels <- c(panels, "frequencies")
    }
    if ("branch_attrs" %in% names(d) || "mutations" %in% names(d)) {
        panels <- c(panels, "entropy")
    }
    if (length(geo_resolutions)) {
        panels <- c(panels, "map")
    }
    panels
}

.nextstrain_display_defaults <- function(d, cols, colorings) {
    res <- list()
    cat_cols <- cols[vapply(d[cols], function(x) {
        is.character(x) || is.factor(x) || is.logical(x)
    }, logical(1))]
    cat_cols <- setdiff(cat_cols, "num_date")
    if (length(cat_cols)) {
        res$color_by <- cat_cols[1]
    } else if (is.list(colorings) && length(colorings)) {
        first <- colorings[[1]]
        if (is.list(first) && !is.null(first$key)) res$color_by <- first$key
    }
    if ("num_date" %in% names(d)) {
        res$distance_measure <- "num_date"
    } else if ("div" %in% names(d)) {
        res$distance_measure <- "div"
    }
    res
}

.complete_nextstrain_meta <- function(meta, d, cols) {
    if (is.null(meta) || length(meta) == 0) {
        meta <- list(title = "exported from treeio",
                     updated = format(Sys.Date(), "%Y-%m-%d"))
    }
    if (!is.list(meta)) {
        stop("`meta` should be a list", call. = FALSE)
    }
    if (is.null(meta$title) || !nzchar(as.character(meta$title))) {
        meta$title <- "exported from treeio"
    }
    if (is.null(meta$updated) || !nzchar(as.character(meta$updated))) {
        meta$updated <- format(Sys.Date(), "%Y-%m-%d")
    }
    if (is.null(meta$colorings) || length(meta$colorings) == 0) {
        meta$colorings <- .nextstrain_colorings(d, cols)
    } else {
        meta$colorings <- .normalize_colorings(meta$colorings)
    }
    if (is.null(meta$geo_resolutions) || length(meta$geo_resolutions) == 0) {
        meta$geo_resolutions <- .nextstrain_geo_resolutions(d, cols)
    }
    if (is.null(meta$filters) || length(meta$filters) == 0) {
        meta$filters <- .nextstrain_filters(d, cols)
    }
    if (is.null(meta$panels) || length(meta$panels) == 0) {
        meta$panels <- .nextstrain_panels(d, cols, meta$geo_resolutions)
    }
    if (is.null(meta$display_defaults) || length(meta$display_defaults) == 0) {
        meta$display_defaults <- .nextstrain_display_defaults(d, cols,
                                                              meta$colorings)
    }
    meta$filters <- .protect_json_array(meta$filters)
    meta$panels <- .protect_json_array(meta$panels)
    meta
}
