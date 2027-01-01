# --- Replacing only the mutated function ---------------------------------------
# A session of a pool can keep the unmutated package loaded, and replace just the
# function that a mutant changes instead of calling load_all(). This is the same as
# loading the mutant if nothing used that function while the package was loading:
# otherwise, an object may have been computed with it, or hold a copy of it.

# For each R file, its top-level expressions and which ones can be replaced: the
# only definition of an ordinary function, which loading the package does not use,
# even through other functions. NULL if no function can be.
swappable_functions <- function(pkg_dir) {
  encoding <- tryCatch(
    read.dcf(file.path(pkg_dir, "DESCRIPTION"), fields = "Encoding")[[1L]],
    error = function(e) "unknown"
  )
  if (!encoding %in% c(NA, "UTF-8")) {
    return(NULL)
  }
  # Including R/unix and R/windows.
  paths <- list.files(file.path(pkg_dir, "R"), "\\.[rRsSq]$", full.names = TRUE, recursive = TRUE)
  files <- tryCatch(lapply(paths, parse_r_file), error = function(e) NULL)
  exprs <- unlist(lapply(files, as.list), recursive = FALSE)
  if (length(exprs) == 0L) {
    return(NULL)
  }
  names <- vapply(exprs, defined_function, character(1))
  hooks <- c(".onLoad", ".onAttach", ".onUnload", ".onDetach")
  at_load <- is.na(names) | names %in% hooks
  used <- lapply(exprs, mentioned_names)
  loading <- unique(unlist(used[at_load]))
  repeat {
    called <- names %in% loading | may_dispatch_to(names, loading)
    reached <- unique(c(loading, names[called & !is.na(names)], unlist(used[called])))
    if (length(reached) == length(loading)) break
    loading <- reached
  }
  repeated <- names[duplicated(names)]
  swappable <- !at_load & !names %in% c(loading, repeated)
  file_of <- rep(basename(paths), lengths(files))
  lapply(split(seq_along(exprs), file_of), function(i) {
    list(exprs = exprs[i], swappable = swappable[i])
  })
}

# Which of `names` could be S3 methods that code mentioning `mentioned` calls: it has
# to mention the generic or, if base R calls it implicitly, the class.
may_dispatch_to <- function(names, mentioned) {
  vapply(names, function(name) {
    dots <- gregexpr(".", name, fixed = TRUE)[[1L]]
    !is.na(name) && dots[[1L]] > 0L && any(
      c(substring(name, 1L, dots - 1L), substring(name, dots + 1L)) %in% mentioned
    )
  }, logical(1), USE.NAMES = FALSE)
}

parse_r_file <- function(path) {
  parse(text = readLines(path, warn = FALSE, encoding = "UTF-8"), keep.source = FALSE)
}

# The name in `name <- function(...) ...`, or NA for any other expression.
defined_function <- function(expr) {
  if (call_name(expr) %in% c("<-", "=") && length(expr) == 3L &&
    (is.symbol(expr[[2L]]) || is.character(expr[[2L]])) &&
    is.call(expr[[3L]]) && identical(expr[[3L]][[1L]], quote(`function`))) {
    as.character(expr[[2L]])
  } else {
    NA_character_
  }
}

# Strings too: functions can be called by name.
mentioned_names <- function(expr) {
  strings <- character()
  walk <- function(x) {
    if (is.character(x)) {
      strings <<- c(strings, x)
    } else if (is.call(x) || is.pairlist(x)) {
      for (part in call_parts(x)) walk(part)
    }
  }
  name <- defined_function(expr)
  if (!is.na(name)) {
    expr <- expr[[3L]]
  }
  walk(expr)
  unique(c(all.names(expr), strings))
}

# How to get the mutant from the unmutated package: list(name, file, index), or NULL
# if it has to be loaded.
find_swap <- function(functions, mutant) {
  original <- functions[[basename(mutant$src)]]
  path <- file.path(mutant$pkg, "R", basename(mutant$src))
  mutated <- tryCatch(as.list(parse_r_file(path)), error = function(e) NULL)
  if (is.null(original) || length(mutated) != length(original$exprs)) {
    return(NULL)
  }
  changed <- which(!mapply(identical, mutated, original$exprs))
  if (length(changed) != 1L || !original$swappable[[changed]]) {
    return(NULL)
  }
  name <- defined_function(mutated[[changed]])
  if (!identical(name, defined_function(original$exprs[[changed]]))) {
    return(NULL)
  }
  list(name = name, file = path, index = changed)
}

# The functions below run in the session, where `h` is the environment with them and
# the state of the session.

# Load the unmutated package and keep it in `h$base`.
load_base_package <- function(h, not_cran) {
  # nocov start
  h$base <- NULL
  Sys.setenv(NOT_CRAN = not_cran)
  # test_dir() sources the helpers itself.
  loaded <- tryCatch({
    suppressMessages(pkgload::load_all(h$pkg_dir, quiet = TRUE, helpers = FALSE))
    TRUE
  }, error = function(e) FALSE)
  if (loaded) {
    ns <- asNamespace(h$package)
    h$base <- list(ns = ns)
    if (h$reuse) {
      names <- ls(ns, all.names = TRUE)
      active <- vapply(names, bindingIsActive, logical(1), env = ns)
      if (any(active) || h$has_mutable_state(ns)) {
        h$base <- NULL
      } else {
        h$base$bindings <- mget(names, envir = ns)
        h$base$state <- h$session_state()
      }
    }
  }
  if (is.null(h$base)) {
    h$no_base <- TRUE
    try(pkgload::unload(h$package), silent = TRUE)
    if (h$reuse) {
      h$restore_session(h$state, h$package)
    }
  }
  !is.null(h$base)
  # nocov end
}

# Whether the package stores something that tests can change and that restoring its
# bindings would not reset.
has_mutable_state <- function(ns) {
  # nocov start
  if (length(ns[[".__NAMESPACE__."]]$DLLs) > 0L) {
    return(TRUE)
  }
  immutable_env <- function(env) {
    identical(env, emptyenv()) || identical(env, globalenv()) || isNamespace(env)
  }
  is_mutable <- function(x) {
    if (is.environment(x)) {
      return(!immutable_env(x))
    }
    if (is.primitive(x)) {
      return(FALSE)
    }
    if (is.function(x)) {
      return(!immutable_env(environment(x)))
    }
    typeof(x) %in% c("externalptr", "weakref", "S4", "promise") ||
      (is.list(x) && any(vapply(unclass(x), is_mutable, logical(1)))) ||
      (!is.null(attributes(x)) && any(vapply(attributes(x), is_mutable, logical(1))))
  }
  internal <- c(".__NAMESPACE__.", ".__S3MethodsTable__.", ".__DEVTOOLS__")
  names <- setdiff(ls(ns, all.names = TRUE), internal)
  any(vapply(names, function(name) is_mutable(get(name, envir = ns)), logical(1)))
  # nocov end
}

# Make the loaded package the mutant that `swap` describes, or the unmutated package
# without `swap$name`. FALSE if it is not possible: load_all() is needed.
use_base_package <- function(h, swap, not_cran) {
  # nocov start
  if (is.null(swap) || isTRUE(h$no_base)) {
    return(FALSE)
  }
  # Packages that import this one have copies of its functions.
  imported <- vapply(loadedNamespaces(), function(ns) {
    ns != "base" && h$package %in% names(getNamespaceImports(ns))
  }, logical(1))
  if (any(imported) || (is.null(h$base) && !h$load_base_package(h, not_cran))) {
    return(FALSE)
  }
  ns <- h$base$ns
  name <- swap$name
  if (is.null(name)) {
    return(TRUE)
  }
  methods <- getNamespaceInfo(ns, "S3methods")
  methods <- methods[methods[, 3L] == name, , drop = FALSE]
  # A method registered once another package loads.
  if (ncol(methods) > 3L && !all(methods[, 4L] %in% c(NA, loadedNamespaces()))) {
    return(FALSE)
  }
  # As pkgload does.
  lines <- readLines(swap$file, warn = FALSE, encoding = "UTF-8")
  srcfile <- srcfilecopy(swap$file, lines, file.mtime(swap$file), isFile = TRUE)
  mutant <- eval(parse(text = lines, srcfile = srcfile)[[swap$index]][[3L]], ns)
  original <- get(name, envir = ns, inherits = FALSE)
  replace <- function(name, env) {
    if (!is.environment(env) || !exists(name, envir = env, inherits = FALSE) ||
      !identical(get(name, envir = env), original)) {
      return(NULL)
    }
    locked <- bindingIsLocked(name, env)
    if (locked) unlockBinding(name, env)
    assign(name, mutant, envir = env)
    if (locked) lockBinding(name, env)
    h$undo <- c(h$undo, list(list(name = name, env = env, value = original)))
  }
  # Before the namespace: an unused method may still be a promise to get the function
  # from there.
  for (method in unique(c(name, paste(methods[, 1L], methods[, 2L], sep = ".")))) {
    for (other in loadedNamespaces()) {
      replace(method, asNamespace(other)[[".__S3MethodsTable__."]])
    }
  }
  attached <- paste0("package:", h$package)
  if (attached %in% search()) {
    replace(name, as.environment(attached))
  }
  replace(name, ns)
  TRUE
  # nocov end
}

# Clean up a reused session: `on_base`, whether the run used the loaded package.
restore_base_package <- function(h, on_base) {
  # nocov start
  ns <- h$base$ns
  if (!on_base || !h$package %in% loadedNamespaces() || !identical(asNamespace(h$package), ns)) {
    h$base <- NULL
    h$undo <- NULL
    return(h$restore_session(h$state, h$package))
  }
  set <- function(name, value, env) {
    if (bindingIsLocked(name, env)) unlockBinding(name, env)
    assign(name, value, envir = env)
  }
  for (change in h$undo) {
    if (exists(change$name, envir = change$env, inherits = FALSE)) {
      set(change$name, change$value, change$env)
    }
  }
  h$undo <- NULL
  # The namespace is locked: tests can only change existing bindings.
  bindings <- h$base$bindings
  for (name in names(bindings)) {
    if (!identical(get(name, envir = ns), bindings[[name]])) {
      set(name, bindings[[name]], ns)
    }
  }
  h$restore_session(h$base$state, h$package, unload = FALSE)
  # nocov end
}
