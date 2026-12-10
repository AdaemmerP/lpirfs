.onLoad <- function(libname, pkgname) {
  S7::methods_register()
}

.onAttach <- function(libname, pkgname) {
  startup_message()
}

# Shown in 1.0.x, so that users of lp_lin() and the other functions of
# 0.2.5 learn about lp() before they run old code.
startup_message <- function() {
  packageStartupMessage(
    "lpirfs 1.0.0 replaces lp_lin() and related functions with lp(). ",
    "See vignette(\"migration\", package = \"lpirfs\")."
  )
}
