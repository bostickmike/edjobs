.onLoad <- function(libname, pkgname) {
  # A zero-request rehearsal (edjobs_offline()): browser sessions started from now on load no page. Readers start
  # their sessions with chromote::ChromoteSession$new(), which takes these default arguments.
  if (edjobs_offline() && requireNamespace("chromote", quietly = TRUE)) {
    tryCatch(chromote::set_chrome_args(unique(c(chromote::get_chrome_args(), edjobs_offline_chrome_args()))),
             error = function(e) NULL)
  }
}
