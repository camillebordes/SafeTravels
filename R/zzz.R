.onAttach <- function(libname, pkgname) {
  msg <- paste0(
    "SafeTravels: Routing Near Shelters in Tel Aviv.\n",
    "WARNING: This package is for research/informational use only.\n",
    "In an emergency, follow official Home Front Command (Pikud HaOref) guidance."
  )
  packageStartupMessage(msg)
}
