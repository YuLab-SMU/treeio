globalVariables(".")

## Register S3 methods for generics from suggested packages when those
## packages become available, without forcing them to be installed.
.register_networx_method <- function() {
    registerS3method("as.networx", "tidynetwork",
                     as.networx.tidynetwork,
                     envir = asNamespace("phangorn"))
}

.onLoad <- function(libname, pkgname) {
    if ("phangorn" %in% loadedNamespaces()) {
        .register_networx_method()
    } else {
        setHook(packageEvent("phangorn", "onLoad"),
                function(...) .register_networx_method())
    }
}


##' @importFrom yulab.utils yulab_msg
.onAttach <- function(libname, pkgname) {
    options(check.tbl_tree.verbose=FALSE)
    packageStartupMessage(yulab_msg(pkgname))
}
