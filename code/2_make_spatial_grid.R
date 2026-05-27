




#' Title
#'
#' @param steps 
#' @param target_res 
#'
#' @returns
#' @export
#'
#' @examples
make_target_grid <- function(steps = readRDS(here::here("data/processed_data/lion_steps")), target_res = 500) {

steps_xmin = floor(min(steps$x1_) / target_res) * target_res
steps_ymin = floor(min(steps$y1_) / target_res) * target_res
steps_xmax = ceiling(max(steps$x1_) / target_res) * target_res
steps_ymax = ceiling(max(steps$y1_) / target_res) * target_res


target_grid <- terra::rast(xmin = steps_xmin, xmax = steps_xmax, ymin = steps_ymin, ymax = steps_ymax, resolution = target_res)


rm(steps)
return(target_grid)

}
