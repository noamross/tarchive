#' Which layers have the results of a pipeline?
#'
#' Looks up every result that the metadata names in every layer. Use it before
#' you share the metadata: what is only in the first layer has to be sent, see
#' [cas_push()].
#'
#' @inheritParams cas_push
#' @returns A data frame with one row per layer: `layer`, `results` (how many
#'   the metadata names), `stored` (how many of them are there, `NA` if this
#'   computer cannot use the layer) and `waiting` (how many are on the list).
#' @export
#' @examples
#' \dontrun{
#' cas_status()
#' }
cas_status <- function(store = targets::tar_config_get("store")) {
  look_again()
  results <- stored_results(store)
  rows <- lapply(split(results, results$repository), \(use) {
    layers <- repository_layers(use$repository[[1]])
    keys <- unique(use$data)
    lapply(seq_along(layers), \(i) {
      layer <- layers[[i]]
      near <- i == 1 && layer$type == "local"
      if (near) {
        layer$path <- local_folder(layer, store)
      }
      readable <- near || usable(layer, "read")
      data.frame(
        layer = layer_label(layer),
        results = length(keys),
        stored = if (readable) sum(layer_has(layer, keys)) else NA_integer_,
        waiting = length(list.files(queue_folder(store, layers, i)))
      )
    })
  })
  rows <- do.call(rbind, unlist(rows, recursive = FALSE, use.names = FALSE))
  rows %||%
    data.frame(
      layer = character(),
      results = integer(),
      stored = integer(),
      waiting = integer()
    )
}
