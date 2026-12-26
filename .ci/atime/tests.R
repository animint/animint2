test.list <- atime::atime_test_list(
  pkg.edit.fun = function(old.Package, new.Package, sha, new.pkg.path) {
    pkg_find_replace <- function(glob, FIND, REPLACE, warn=TRUE){
      atime::glob_find_replace(file.path(new.pkg.path, glob), FIND, REPLACE, warn)
    }
    pkg_find_replace(
      "DESCRIPTION", 
      paste0("Package:\\s+", old.Package),
      paste("Package:", new.Package))
    Package_ <- gsub(".", "_", old.Package, fixed=TRUE)
    new.Package_ <- paste0(Package_, "_", sha)
    pkg_find_replace(
      file.path("src", "RcppExports.cpp"),
      paste0("R_init_", Package_),
      paste0("R_init_", new.Package_))
    pkg_find_replace(
      file.path("R", "RcppExports.R"),
      sprintf("PACKAGE = '%s'", old.Package),
      sprintf("PACKAGE = '%s'", new.Package),
      warn=FALSE)#does not appear if registration used.
    pkg_find_replace(
      file.path("R", "*.R"),
      "browser\\(\\)",
      "",
      warn=FALSE)#only appears in some commits.
    pkg_find_replace(
      "NAMESPACE",
      sprintf('useDynLib\\("?%s"?', Package_),
      paste0('useDynLib(', new.Package))
    unlink(file.path(new.pkg.path, "man", "*")) # to avoid broken Sexpr https://github.com/animint/animint2/issues/340
  },
  "getCommonChunk numeric polygons #258"=atime::atime_test(
    expr={
      result <- animint2:::getCommonChunk(
        data.table::copy(built), "selected", list(group="group"))
      stopifnot(!is.null(result), nrow(result$common) == 4*N)
    },
    setup={
      built <- data.table::data.table(
        group=rep(seq_len(N), each=20),
        selected=rep(rep(1:5, each=4), N),
        x=rep(c(0, 1, 1, 0), N*5),
        y=rep(c(0, 0, 1, 1), N*5),
        fill=rep(rep(1:5, each=4), N))
    },
    seconds.limit=0.1,
    Slow="a938bfda0df4a8e8a337b1321fa294708895c47b"
  ),
  ## Adapted from https://github.com/animint/animint2/issues/235#issuecomment-3342083861
  "getCommonChunk improved in #238"=atime::atime_test(
    expr=animint2:::getCommonChunk(built, "showSelected", list(group="group")),
    setup={
      built <- data.table(
        x=1:N,
        group=rep(seq(1,N/2), each=2),
        showSelected=1:2)
    },
    seconds.limit=0.1,
    Slow="352f7e10040cb9de6ddd16416d342e9746c14c7a", # Parent of the first commit (https://github.com/animint/animint2/commit/121a11399e7d6ca6c822cd22472886c6d4d8cf10) of the PR (https://github.com/animint/animint2/pull/238/commits).
    Fast="fe051f44b61cc9f494387165ff894c14fd4e077c", # Merge commit of the first speed improvement PR (https://github.com/animint/animint2/pull/238) in Sep 2026.
    bisect.commits=c(
      FixLegend="d6e41e69", # 5 Oct 2025 commit with better performance.
      CIfixed="1295c2e4381dedcad8c10d25e7120342666fbd0a") # Merge commit of PR which fixed atime CI in Nov 2026, worse performance.
  )
)
