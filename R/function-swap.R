# --- Replacing only the mutated code --------------------------------------------
# A session of a pool can keep the unmutated package loaded and, instead of calling
# load_all(), only evaluate the top-level expression that a mutant changes:
#
# - a function, if loading the package does not use it, and its aliases. Its callers
#   look it up by name, but an object computed with it while loading would be outdated;
# - in a fork, another assignment, e.g. of an R6 class or of functions made by
#   local(), and the assignments computed from it; or an S4 method.
#
# This needs to know which names an expression uses while the package loads, and
# which ones only later, when the functions it contains are called.

load_hooks <- c(".onLoad", ".onAttach", ".onUnload", ".onDetach")

# Calls whose effects go beyond the value they return.
side_effect_calls <- c(
  "setClass", "setClassUnion", "setRefClass", "setGeneric", "setMethod", "setReplaceMethod",
  "setValidity", "setOldClass", "setIs", "makeActiveBinding", "delayedAssign", "assign",
  "registerS3method", "setHook", "library", "require", "options", "Sys.setenv"
)

# The top-level expressions of the package, in load order, as returned by
# load_node(), and `loading`, the names used while it loads. NULL if unsupported.
analyze_loading <- function(pkg_dir) {
  desc <- tryCatch(read.dcf(file.path(pkg_dir, "DESCRIPTION")), error = function(e) NULL)
  field <- function(name) if (name %in% colnames(desc)) desc[[1L, name]] else NA_character_
  if (is.null(desc) || !field("Encoding") %in% c(NA, "UTF-8")) {
    return(NULL)
  }
  paths <- r_files_in_load_order(pkg_dir, field(
    if (paste0("Collate.", .Platform$OS.type) %in% colnames(desc)) {
      paste0("Collate.", .Platform$OS.type)
    } else {
      "Collate"
    }
  ))
  files <- tryCatch(lapply(paths, parse_r_file), error = function(e) NULL)
  if (length(unlist(files)) == 0L) {
    return(NULL)
  }
  nodes <- unlist(Map(function(path, exprs) {
    lapply(seq_along(exprs), function(i) {
      c(load_node(exprs[[i]]), list(path = path, index = i, expr = exprs[[i]]))
    })
  }, paths, files), recursive = FALSE, use.names = FALSE)

  # Like S3 methods, S4 methods may be called implicitly if their class is used. Not
  # those of the generics of the package, which have to be called by name.
  generics <- unlist(lapply(nodes, `[[`, "generic"))
  nodes <- lapply(nodes, function(node) {
    node$id <- c(node$triggers, deparse(node$expr[[1L]]))
    if (isTRUE(node$method_of %in% generics)) node$triggers <- node$method_of
    node
  })

  analysis <- new.env(parent = emptyenv())
  analysis$nodes <- nodes
  analysis$names <- vapply(nodes, function(node) node$name, character(1))
  # What makes the package use the contents of a node, including by S3 dispatch.
  triggers <- lapply(nodes, function(node) c(node$triggers, dispatch_parts(node$name)))
  analysis$triggers <- list(
    name = unlist(triggers), node = rep(seq_along(nodes), lengths(triggers))
  )
  analysis$repeated <- unique(analysis$names[duplicated(analysis$names, incomparables = NA)])
  analysis$loading <- reached_names(analysis, unlist(lapply(nodes, `[[`, "executed")))
  analysis
}

r_files_in_load_order <- function(pkg_dir, collate) {
  # Including R/unix and R/windows.
  files <- list.files(file.path(pkg_dir, "R"), "\\.[rRsSq]$", recursive = TRUE)
  files <- sort(files, method = "radix")
  if (!is.na(collate)) {
    first <- scan(text = collate, what = "", quote = "'\"", quiet = TRUE)
    files <- c(intersect(first, files), setdiff(files, first))
  }
  file.path(pkg_dir, "R", files)
}

parse_r_file <- function(path) {
  parse(text = readLines(path, warn = FALSE, encoding = "UTF-8"), keep.source = FALSE)
}

# Describes a top-level expression:
# - `kind`: "function", "alias" (`name <- other_name`), "hook", "value" (another
#   assignment), "method" (of S4) or "other";
# - `name`: the name it assigns, or NA;
# - `executed`: the names it uses while the package loads;
# - `contents`: those it may use later, if one of `triggers` is used;
# - `copies`: the name of the object that it copies without using it.
load_node <- function(expr) {
  assigns <- call_name(expr) %in% c("<-", "=") && length(expr) == 3L &&
    (is.symbol(expr[[2L]]) || is.character(expr[[2L]]))
  name <- if (assigns) as.character(expr[[2L]]) else NA_character_
  value <- if (assigns) expr[[3L]] else expr
  contents <- mentioned_names(value)
  node <- function(kind, executed = contents, triggers = name) {
    list(kind = kind, name = name, executed = executed, contents = contents, triggers = triggers)
  }

  if (assigns && is.call(value) && identical(value[[1L]], quote(`function`))) {
    return(if (name %in% load_hooks) node("hook") else node("function", character()))
  }
  if (assigns) {
    if (is.symbol(value)) {
      return(c(node("alias", character()), copies = contents))
    }
    if (call_name(value) == "R6Class") {
      # `inherit` is only evaluated by $new().
      args <- without_arguments(value, "inherit", drop_first_string = TRUE)
      return(node("value", mentioned_names(args, functions = FALSE)))
    }
    return(node("value"))
  }
  call <- call_name(value)
  if (call %in% c("setGeneric", "setClass") && length(value) > 1L &&
    is.character(value[[2L]])) {
    # Creating a generic or a class does not use it.
    args <- without_arguments(value, drop_first_string = TRUE)
    result <- node("other", mentioned_names(args, functions = call == "setClass"))
    result$generic <- if (call == "setGeneric") value[[2L]]
    return(result)
  }
  if (call %in% c("setMethod", "setReplaceMethod")) {
    args <- as.list(tryCatch(
      match.call(function(f, signature, definition, where, valueClass, sealed) NULL, value),
      error = function(e) NULL
    ))[-1L]
    signature <- mentioned_names(args$signature)
    if (is.character(args$f) && setequal(names(args), c("f", "signature", "definition"))) {
      result <- node(
        "method",
        executed = mentioned_names(args$definition, functions = FALSE),
        triggers = c(
          paste0(args$f, if (call == "setReplaceMethod") "<-"), args$f,
          setdiff(signature, c("c", "signature", "ANY"))
        )
      )
      result$method_of <- args$f
      if (is.symbol(args$definition)) {
        result$copies <- result$executed
        result$executed <- character()
      }
      return(result)
    }
  }
  node("other")
}

without_arguments <- function(call, names = character(), drop_first_string = FALSE) {
  drop <- names(call) %in% names
  if (length(drop) == 0L) {
    drop <- logical(length(call))
  }
  if (drop_first_string && length(call) > 1L && is.character(call[[2L]])) {
    drop[[2L]] <- TRUE
  }
  call[!drop]
}

# Strings too: functions can be called by name. With `functions = FALSE`, without what
# is inside function definitions.
mentioned_names <- function(expr, functions = TRUE) {
  found <- character()
  walk <- function(x) {
    if (is.character(x)) {
      found <<- c(found, x)
    } else if (is.symbol(x)) {
      found <<- c(found, as.character(x))
    } else if (call_name(x) == "setOldClass" && all(all.names(x) %in% c("setOldClass", "c"))) {
      # Declaring a class does not use it.
      found <<- c(found, "setOldClass")
    } else if (is.pairlist(x) ||
      (is.call(x) && (functions || !identical(x[[1L]], quote(`function`))))) {
      for (part in call_parts(x)) walk(part)
    }
  }
  walk(expr)
  unique(found)
}

# `names`, and all those used by the code they refer to.
reached_names <- function(analysis, names) {
  reached <- unique(names)
  repeat {
    called <- logical(length(analysis$nodes))
    called[analysis$triggers$node[analysis$triggers$name %in% reached]] <- TRUE
    used <- lapply(analysis$nodes[called], function(node) c(node$name, node$contents))
    more <- unique(c(reached, setdiff(unlist(used), NA)))
    if (length(more) == length(reached)) {
      return(reached)
    }
    reached <- more
  }
}

# If `name` is an S3 method, the possible names of its generic and of its class. Code
# that calls it mentions the generic or, if base R calls it implicitly, the class.
dispatch_parts <- function(name) {
  dots <- gregexpr(".", name, fixed = TRUE)[[1L]]
  if (is.na(name) || dots[[1L]] < 0L) {
    return(character())
  }
  c(substring(name, 1L, dots - 1L), substring(name, dots + 1L))
}

# Whether evaluating an assignment again only changes the value it assigns.
can_evaluate_again <- function(analysis, node) {
  !node$name %in% analysis$repeated &&
    !any(node$contents %in% side_effect_calls)
}

# The indices of the nodes to evaluate, in load order, when the `changed` one does,
# or NULL if the package has to be loaded.
nodes_to_evaluate <- function(analysis, changed) {
  nodes <- analysis$nodes
  node <- nodes[[changed]]
  unused <- function(node) {
    !any(c(node$name, node$triggers, dispatch_parts(node$name)) %in% analysis$loading)
  }
  # The only method for its signature, or the only definition of its name.
  unique_definition <- function(node) {
    if (node$kind != "method") {
      return(!node$name %in% analysis$repeated)
    }
    sum(vapply(nodes, function(other) {
      other$kind == "method" && identical(other$id, node$id)
    }, logical(1))) == 1L
  }
  can_evaluate <- function(node) {
    if (node$kind == "value") {
      can_evaluate_again(analysis, node)
    } else {
      node$kind %in% c("function", "alias", "method") && unused(node) && unique_definition(node)
    }
  }
  if (!can_evaluate(node)) {
    return(NULL)
  }
  selected <- changed
  repeat {
    changed_names <- analysis$names[selected]
    depends <- vapply(seq_along(nodes), function(i) {
      any(nodes[[i]]$copies %in% changed_names) ||
        (length(nodes[[i]]$executed) > 0L && any(changed_names %in% executed_names(analysis, i)))
    }, logical(1))
    more <- setdiff(which(depends), selected)
    if (length(more) == 0L) {
      return(sort(selected))
    }
    if (!all(vapply(nodes[more], can_evaluate, logical(1)))) {
      return(NULL)
    }
    selected <- c(selected, more)
  }
}

# The names used while the i-th node is evaluated, even indirectly.
executed_names <- function(analysis, i) {
  if (is.null(analysis$executed)) {
    analysis$executed <- vector("list", length(analysis$nodes))
  }
  if (is.null(analysis$executed[[i]])) {
    analysis$executed[[i]] <- reached_names(analysis, analysis$nodes[[i]]$executed)
  }
  analysis$executed[[i]]
}

# The names that are not defined yet, or not with their final value, when the package
# evaluates the i-th node.
names_defined_from <- function(analysis, i) {
  later <- seq_along(analysis$nodes) >= i
  # E.g. if (...) name <- ...
  others <- vapply(analysis$nodes, function(node) node$kind == "other", logical(1))
  before <- setdiff(analysis$names[!later], analysis$repeated)
  inside <- setdiff(unlist(lapply(analysis$nodes[later & others], `[[`, "contents")), before)
  setdiff(c(analysis$names[later], inside), NA)
}

# How to get the mutant from the unmutated package: the expressions to evaluate, as
# list(kind, name, file, index, later), or NULL if it has to be loaded.
find_swap <- function(analysis, mutant) {
  in_file <- which(vapply(analysis$nodes, function(node) {
    basename(node$path) == basename(mutant$src)
  }, logical(1)))
  path <- file.path(mutant$pkg, "R", basename(mutant$src))
  mutated <- tryCatch(as.list(parse_r_file(path)), error = function(e) NULL)
  if (length(mutated) != length(in_file)) {
    return(NULL)
  }
  original <- lapply(analysis$nodes[in_file], `[[`, "expr")
  changed <- which(!mapply(identical, mutated, original))
  if (length(changed) != 1L) {
    return(NULL)
  }
  before <- load_node(original[[changed]])
  after <- load_node(mutated[[changed]])
  same <- c("kind", "name", "triggers", "copies")
  if (!identical(before[same], after[same])) {
    return(NULL)
  }
  steps <- lapply(nodes_to_evaluate(analysis, in_file[[changed]]), function(i) {
    node <- analysis$nodes[[i]]
    list(
      kind = node$kind, name = node$name, index = node$index,
      file = if (i == in_file[[changed]]) path else node$path,
      later = if (node$kind %in% c("value", "alias")) names_defined_from(analysis, i)
    )
  })
  if (length(steps) > 0L) steps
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

# Make the loaded package the mutant that `swap` describes (see find_swap()), or the
# unmutated package if it is empty. FALSE if it is not possible: load_all() is needed.
use_base_package <- function(h, swap, not_cran) {
  # nocov start
  if (is.null(swap) || isTRUE(h$no_base)) {
    return(FALSE)
  }
  # A reused session could not undo the others.
  only_functions <- all(vapply(swap, function(step) {
    step$kind %in% c("function", "alias")
  }, logical(1)))
  # Packages that import this one have copies of its functions.
  imported <- vapply(loadedNamespaces(), function(ns) {
    ns != "base" && h$package %in% names(getNamespaceImports(ns))
  }, logical(1))
  if ((h$reuse && !only_functions) || any(imported) ||
    (is.null(h$base) && !h$load_base_package(h, not_cran))) {
    return(FALSE)
  }
  ns <- h$base$ns
  methods <- getNamespaceInfo(ns, "S3methods")
  methods <- methods[methods[, 3L] %in% lapply(swap, `[[`, "name"), , drop = FALSE]
  # A method registered once another package loads.
  if (ncol(methods) > 3L && !all(methods[, 4L] %in% c(NA, loadedNamespaces()))) {
    return(FALSE)
  }
  for (step in swap) {
    # As pkgload does.
    lines <- readLines(step$file, warn = FALSE, encoding = "UTF-8")
    srcfile <- srcfilecopy(step$file, lines, file.mtime(step$file), isFile = TRUE)
    expr <- parse(text = lines, srcfile = srcfile)[[step$index]]
    if (step$kind == "method") {
      h$replace_s4_method(expr, ns)
    } else {
      s3_names <- paste(methods[, 1L], methods[, 2L], sep = ".")[methods[, 3L] == step$name]
      value <- h$eval_without(step$later, expr[[3L]], ns)
      h$replace_binding(h, step$name, value, ns, s3_names)
    }
  }
  TRUE
  # nocov end
}

# Evaluate `expr` in the namespace, failing if it uses one of `names`: while the
# package loads, they do not exist yet.
eval_without <- function(names, expr, ns) {
  # nocov start
  names <- intersect(as.character(names), ls(ns, all.names = TRUE))
  values <- mget(names, envir = ns)
  locked <- vapply(names, bindingIsLocked, logical(1), env = ns)
  on.exit(for (name in names) {
    assign(name, values[[name]], envir = ns)
    if (locked[[name]]) lockBinding(name, ns)
  })
  for (name in names) {
    if (locked[[name]]) unlockBinding(name, ns)
    delayedAssign(name, stop("not defined yet"), baseenv(), ns)
  }
  eval(expr, ns)
  # nocov end
}

# Replace the value of `name` in the namespace, and its copies.
replace_binding <- function(h, name, value, ns, s3_names) {
  # nocov start
  original <- get(name, envir = ns, inherits = FALSE)
  replace <- function(name, env) {
    if (!is.environment(env) || !exists(name, envir = env, inherits = FALSE) ||
      !identical(get(name, envir = env), original)) {
      return(NULL)
    }
    locked <- bindingIsLocked(name, env)
    if (locked) unlockBinding(name, env)
    assign(name, value, envir = env)
    if (locked) lockBinding(name, env)
    h$undo <- c(h$undo, list(list(name = name, env = env, value = original)))
  }
  # Before the namespace: an unused method may still be a promise to get the function
  # from there.
  for (method in unique(c(name, s3_names))) {
    for (other in loadedNamespaces()) {
      replace(method, asNamespace(other)[[".__S3MethodsTable__."]])
    }
  }
  attached <- paste0("package:", h$package)
  if (attached %in% search()) {
    replace(name, as.environment(attached))
  }
  replace(name, ns)
  # nocov end
}

# setMethod() does not work in a namespace, which is locked. Define the method from
# the global environment, and move it to the table of methods of the package.
replace_s4_method <- function(expr, ns) {
  # nocov start
  global <- globalenv()
  before <- ls(global, all.names = TRUE)
  expr$where <- global
  eval(expr, ns)
  new <- setdiff(ls(global, all.names = TRUE), before)
  for (table in grep("^[.]__T__", new, value = TRUE)) {
    for (signature in ls(global[[table]], all.names = TRUE)) {
      assign(signature, global[[table]][[signature]], envir = ns[[table]])
    }
  }
  rm(list = new, envir = global)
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
