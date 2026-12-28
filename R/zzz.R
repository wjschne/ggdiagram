.onLoad <- function(libname, pkgname) {
  if ("S7_on_load" %in% getNamespaceExports("S7")) {
    suppressMessages(getExportedValue("S7", "S7_on_load")()) # nocov
  } else {
    suppressMessages(S7::methods_register()) # nocov
  }
  strip_class_srcrefs(topenv(environment()))
  force_srcfile_bindings(topenv(environment()))
}

# Force the lazy-loaded bindings of the source files that srcrefs point to.
#
# With source kept, every function's srcref points to a `srcfilealias`
# environment (one for each R file), and each of those to one
# `srcfilecopy` holding the package's source lines. These environments are
# lazy-loaded, so their bindings start as promises. Serializing an
# unforced promise writes its environment too, which reaches the rest of
# the lazy-load database: a plot of one labeled rectangle was 388 MB.
# Forced, the source lines (about 1 MB) are all that is written. Installs
# without source references are left alone.
force_srcfile_bindings <- function(ns) {
  probe <- get0("path_layout", envir = ns, inherits = FALSE)
  if (is.null(attr(probe, "srcref"))) return(invisible(FALSE))
  seen <- list()
  force_srcfile <- function(sf) {
    if (!is.environment(sf)) return()
    for (e in seen) if (identical(e, sf)) return()
    seen[[length(seen) + 1L]] <<- sf
    for (b in ls(sf, all.names = TRUE)) {
      # (a binding that came from another package's lazy-load database cannot
      # be read if that package is no longer where it was at installation. It
      # is emptied, as its promise would be written with its environment)
      v <- tryCatch(get(b, envir = sf, inherits = FALSE), error = \(e) {
        assign(b, character(0), envir = sf)
        NULL
      })
      if (inherits(v, "srcfile")) force_srcfile(v)
    }
  }
  visit <- function(f) {
    if (inherits(f, "ggproto_method")) f <- environment(f)$f
    if (!is.function(f) || is.primitive(f)) return()
    force_srcfile(attr(attr(f, "srcref", exact = TRUE), "srcfile",
                       exact = TRUE))
  }
  visit_methods <- function(env) {
    for (nm in ls(env, all.names = TRUE)) {
      obj <- get(nm, envir = env, inherits = FALSE)
      if (is.environment(obj)) visit_methods(obj) else visit(obj)
    }
  }
  for (nm in ls(ns, all.names = TRUE)) {
    obj <- get0(nm, envir = ns, inherits = FALSE)
    if (inherits(obj, "ggproto")) {
      for (m in ls(obj, all.names = TRUE)) visit(get(m, envir = obj))
    } else if (is.function(obj)) {
      visit(obj)
      methods <- attr(obj, "methods", exact = TRUE)
      if (inherits(obj, "S7_generic") && is.environment(methods)) {
        visit_methods(methods)
      }
    }
  }
  invisible(TRUE)
}

# Remove source references from the S7 classes in the namespace.
#
# Every S7 object stores a copy of its class (a function) in its
# `_S7_class` attribute. When the package is installed with source kept
# (e.g., `R CMD INSTALL --with-keep.source` or `R_KEEP_PKG_SOURCE=yes`),
# each class and its constructor, getters, and setters carry srcrefs that
# point to the entire package source. Serializing a single object (e.g., in
# a knitr/Quarto cache) can then exceed 60 MB. Stripping the srcrefs makes
# objects small again. Installs without source references are left alone.
strip_class_srcrefs <- function(ns) {
  # Check one class first: every object in the namespace is lazy-loaded, and
  # scanning them all forces each one to load, which takes seconds. Installs
  # without source references (the usual case) stop here.
  probe <- get0("ob_point", envir = ns, inherits = FALSE)
  if (is.null(attr(probe, "srcref"))) return(invisible(FALSE))
  is_class <- function(x) inherits(x, "S7_class")
  nms <- ls(ns, all.names = TRUE)
  classes <- Filter(function(nm) {
    is_class(get0(nm, envir = ns, inherits = FALSE))
  }, nms)
  for (nm in classes) {
    obj <- get(nm, envir = ns)
    if (bindingIsLocked(nm, ns)) next # nocov
    stripped <- strip_srcref(obj)
    assign(nm, stripped, envir = ns)
    # A redefault() preset (e.g., `ob_latent`, a copy of `ob_circle`) is
    # bound under another name and shares its class's constructor
    # environment, so it must not replace the class reference below, or
    # every object of the class would report the preset as its class.
    if (!identical(nm, attr(stripped, "name", exact = TRUE))) next
    # S7 (>= 1.0) constructors find their class through a reference stored
    # in the constructor's enclosing environment; new objects copy that
    # class, so it must be replaced as well.
    ctor_env <- environment(attr(stripped, "constructor"))
    if (is.environment(ctor_env) &&
        exists(".S7_class_ref", envir = ctor_env, inherits = FALSE) &&
        !bindingIsLocked(".S7_class_ref", ctor_env)) {
      ref <- get(".S7_class_ref", envir = ctor_env, inherits = FALSE)
      if (inherits(ref, "S7_class_ref")) {
        ref$class <- stripped
      } else {
        assign(".S7_class_ref", stripped, envir = ctor_env)
      }
    }
  }
  invisible(TRUE)
}

strip_srcref_lang <- function(x) {
  if (is.call(x) || is.expression(x)) {
    attr(x, "srcref") <- NULL
    attr(x, "srcfile") <- NULL
    attr(x, "wholeSrcref") <- NULL
    # A `function(...)` literal inside a body stores its srcref as the
    # call's 4th element. Set it to NULL rather than dropping it.
    if (is.call(x) && identical(x[[1]], as.name("function")) &&
        length(x) >= 4) {
      x[4] <- list(NULL)
    }
    for (i in seq_along(x)) {
      el <- x[[i]]
      if (!missing(el) && !is.null(el)) x[[i]] <- strip_srcref_lang(el)
    }
  }
  x
}

strip_srcref <- function(x) {
  if (is.environment(x) || is.null(x)) return(x)
  if (is.function(x)) {
    if (!is.primitive(x)) {
      att <- attributes(x)
      att$srcref <- NULL
      body(x) <- strip_srcref_lang(body(x))
      attributes(x) <- lapply(att, strip_srcref)
    }
    return(x)
  }
  if (is.list(x)) {
    att <- attributes(x)
    for (i in seq_along(x)) {
      if (!is.null(x[[i]])) x[[i]] <- strip_srcref(x[[i]])
    }
    att$srcref <- NULL
    att_names <- setdiff(names(att), "names")
    att[att_names] <- lapply(att[att_names], strip_srcref)
    attributes(x) <- att
    return(x)
  }
  x
}

# enable usage of <S7_object>@name in package code
#' @rawNamespace if (getRversion() < "4.3.0") importFrom("S7", "@")
NULL

.onUnload <- function(...) {
  if ("S7_on_unload" %in% getNamespaceExports("S7")) {
    getExportedValue("S7", "S7_on_unload")()
  }
}

if ("S7_on_build" %in% getNamespaceExports("S7")) {
  getExportedValue("S7", "S7_on_build")()
}

# Make the classes stored in the signatures of S7 methods small.
#
# S7 keeps the signature of each method in its `signature` attribute, with
# a full copy of every class in it (over 1 MB for some shapes). The first use
# of a generic in a session loads all its methods, so the first arc drawn
# by `connect()` waited about 3 s for the 183 methods of `intersection()`.
# S7 finds methods by class name in the generic's method table, and uses the
# signature only to print them, which needs only the names of the classes.
# So the properties, constructors, and validators of these copies are
# removed. The classes themselves are not changed.
slim_method_signatures <- function(ns) {
  slim_class <- function(x) {
    if (!inherits(x, "S7_class")) return(x)
    attr(x, "properties") <- list()
    attr(x, "constructor") <- NULL
    attr(x, "validator") <- NULL
    attr(x, "parent") <- slim_class(attr(x, "parent", exact = TRUE))
    x
  }
  slim_env <- function(env) {
    for (nm in ls(env, all.names = TRUE)) {
      obj <- get(nm, envir = env, inherits = FALSE)
      if (is.environment(obj)) {
        slim_env(obj)
      } else if (inherits(obj, "S7_method")) {
        signature <- attr(obj, "signature", exact = TRUE)
        signature[] <- lapply(signature, slim_class)
        attr(obj, "signature") <- signature
        assign(nm, obj, envir = env)
      }
    }
  }
  for (nm in ls(ns, all.names = TRUE)) {
    obj <- get(nm, envir = ns, inherits = FALSE)
    if (inherits(obj, "S7_generic")) {
      methods <- attr(obj, "methods", exact = TRUE)
      if (is.environment(methods)) {
        slim_env(methods)
      }
    }
  }
  invisible(NULL)
}

slim_method_signatures(environment())

# Byte-compile the methods of the package's S7 generics.
#
# R CMD INSTALL byte-compiles the functions bound in the namespace, but S7
# stores methods inside each generic's method table, so they are left
# uncompiled and R's JIT compiles each one the first time it is called in a
# session (noticeable when a document first draws a complex diagram).
# Compiling them at install time does not change what they do. This runs
# only during installation, not with pkgload::load_all().
compile_s7_methods <- function(ns) {
  compile_env <- function(env) {
    for (nm in ls(env, all.names = TRUE)) {
      obj <- get(nm, envir = env, inherits = FALSE)
      if (is.environment(obj)) {
        compile_env(obj)
      } else if (is.function(obj) && !is.primitive(obj)) {
        assign(nm, compiler::cmpfun(obj), envir = env)
      }
    }
  }
  for (nm in ls(ns, all.names = TRUE)) {
    obj <- get(nm, envir = ns, inherits = FALSE)
    if (inherits(obj, "S7_generic")) {
      methods <- attr(obj, "methods", exact = TRUE)
      if (is.environment(methods)) {
        compile_env(methods)
      }
    }
  }
  invisible(NULL)
}

if (nzchar(Sys.getenv("R_INSTALL_PKG"))) {
  compile_s7_methods(environment())
}
