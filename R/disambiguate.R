# Source file: disambi.R
#
# GPL-3 License
#
# Copyright (C) 2019-2026 Victor Ordu.

#' Disambiguate Synonymous States and LGAs
#' 
#' Some LGAs in Nigeria bear the name of the States to which they belong to.
#' This function will apply an attribute to such an LGA to distinguish it from
#' its State.
#' 
#' @details For \code{state}, if it is not provided by the user, an interactive
#' prompt will be presented to the user to select the appropriate state - but 
#' only in interactive sessions; if run as a batch command, this function
#' will signal an error.
#'
#' @param lga An object of class \code{lgas} of length \code{1L}.
#' @param state The name of the State to which the LGA is to belong to.
#' @param ... Arguments to be passed to \code{\link[utils]{menu}}.
#' 
#' @return The object of class \code{lgas} with the (possibly) modified 
#' \code{State} attribute.
#' 
#' @importFrom cli cli_abort
#' @importFrom rlang %@%
#' @importFrom rlang %@%<-
#' @importFrom rlang is_null
#' @importFrom utils menu
#' 
#' @export
#' 
#' @examples
#' obi.lga <- lgas("Obi")    # Warning
#' try(map_ng(obi.lga))      # Error
#' 
#' obi.benue <- disambiguate_lga(obi.lga, "Benue")
#' 
#' if (interactive()) {
#'   map_ng(obi.benue)
#' } 
disambiguate_lga <- function(lga, state = NULL, ...)
{
  if (!inherits(lga, "lgas")) {
    cli_abort("Expected an object of class `lgas`")
  }
  if (length(lga) > 1L) {
    cli_abort("Disambiguation is only done for objects with one element")
  }
  lgattr <- lga %@% "State"
  
  if (is_null(state)) {
    if (!interactive()) {
      cli_abort("This operation can only be done in interactive mode")
    }
    if (length(lgattr) > 1L) {
      stopifnot(all(is_state(lgattr)))
      title <- sprintf("Which State does '%s LGA' belong to?", lga)
      opt <- menu(lgattr, title = title, ...)
      state <- lgattr[opt]
    }
  }
  lga %@% "State" <- state
  if (isFALSE(.lga_state_is_valid(lga))) {
    cli_abort("{as.character(lga)} LGA is not in {state} State")
  }
  lga
}

menu <- NULL
interactive <- NULL



## Checks whether the 'State' attribute of an lgas object is actually
## the correct one for that LGA. This function is provided for cases
## where a State attribute is wrongfully enforced on a LGA name. This
## could happen inadvertently when implementing some of these functions.
## Note that when no `State` attribute exists, the function will return
## `logical(0)` which will always evaluate to `FALSE` in a conditional
## check with base::isFALSE (or rlang::is_false) and the counterpart.
## However, with a negation operator (i.e. `!`) it still evaluates to 
# `logical(0)`.
#' @importFrom rlang %@%
#' @importFrom rlang current_env
.lga_state_is_valid <- function(x)
{
  stopifnot(exprs = {
    is_lga(x)
    length(x) == 1L
  })
  # data("lgas_nigeria", envir = current_env())
  lgastr <- as.character(x)
  s <- x %@% "State"
  lga.states <- lgas_nigeria$state[lgas_nigeria$lga == lgastr]
  s %in% lga.states
}
