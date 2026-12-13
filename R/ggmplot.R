
#' Title
#' 
#' Similar to gmplot but using ggmap package
#' @param coords_to_fit either a vector or a tibble of coordinates named 
#' GPSLatitude, GPSLongitude
#' @param maxzoom api range is from 1 (whole world) to 25 (building)
#' @param api_key api key for access to static maps
#' @param xsize image size to return 
#' @param ysize image size to return
#'
#' @return a ggplot scaled to fit coords_to_fit with a static map background
#' @export
#'
#' @examples
#' \dontrun{
#' # needs a google maps api key
#' ggmplot(c(48.858, 2.294), api_key = "YOUR_API_KEY")
#' }
ggmplot <- function(coords_to_fit,
                    maxzoom = 18, 
                    api_key = Sys.getenv("GOOGLE_MAPS_APIKEY"),
                    xsize = 600,
                    ysize = 600
                    ){
  
  # if no api key has been set/provided then prompt for it
  if (api_key == ""){
    api_key <- readline(prompt="Please enter google maps api key: ")  
    Sys.setenv(GOOGLE_MAPS_APIKEY=api_key)
  }
  
  # check structure of coords_to_fit and conevrt to a tibble
  # with latitude and longitude
  
  if( "data.frame" %in% class(coords_to_fit)){
    coords <- coords_to_fit %>%
      dplyr::transmute(GPSLatitude, GPSLongitude)
    
  } else if("matrix" %in% class(coords_to_fit)){
    coords <- tibble::tibble(GPSLatitude = coords_to_fit[,1],
                             GPSLongitude = coords_to_fit[,2])
  } else {
    coords <- tibble::tibble(GPSLatitude = coords_to_fit[1],
                             GPSLongitude = coords_to_fit[2])
  }
  
  # from coords to fit work out the zoom needed to fit these
  if(nrow(coords) == 1){
    coord_center <- as.numeric(coords[1,]) 
    est_zoom <- maxzoom
    rng <- tibble::tibble(
      minlat = coord_center[1] - 1,
      maxlat = coord_center[1] + 1,
      minlon = coord_center[2] - 1,
      maxlon = coord_center[2] + 1
    )
    
  } else{
    rng <- coords %>%
      dplyr::summarise(
        minlat = min(GPSLatitude, na.rm = TRUE),
        maxlat = max(GPSLatitude, na.rm = TRUE),
        minlon = min(GPSLongitude, na.rm = TRUE),
        maxlon = max(GPSLongitude, na.rm = TRUE),
        zm = gmestzoom(c(maxlon,maxlat), c(minlon,minlat)),
        cntrlat = geosphere::midPoint(p1 = c(maxlon,maxlat), p2 = c(minlon,minlat))[2],
        cntrlon = geosphere::midPoint(p1 = c(maxlon,maxlat), p2 = c(minlon,minlat))[1]
      )
    coord_center <- c(rng$cntrlat, rng$cntrlon)
    est_zoom <- min(rng$zm-1, maxzoom)
  }
  
  ggmap::register_google(key = api_key)
  
  rc <- ggmap::get_googlemap(center = c(coord_center[2], coord_center[1]),
                             zoom = est_zoom,
                             scale = 2,
                             maptype = "roadmap",
                             size = c(xsize,ysize))
  
  # build an empty pplot woth correct dimensions for tile
  rc <- ggmap::ggmap(rc)
  
  return(rc)
}