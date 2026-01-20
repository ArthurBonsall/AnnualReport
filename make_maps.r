# =============================================================
# c:/1work/ProjectMgt/Annual_Project_Report/make_maps.r
# Created: 03 Sep 2015 10:53:30

#
# DESCRIPTION:
#
#
#
# A. Cottrill
# =============================================================



make_maps <- function(pts, mapdir, gisfiles) {
  ## Purpose: given an array of sample points, make a map for each project
  ## ----------------------------------------------------------------------
  ## Arguments: pts - dataframe that contains two columns: prj_cd and
  ## st_astext
  ## st_astext contains the coordinates of a sampling location in
  ## well-known-text format (i.e. - 'POINT(<dd_lon> <dd_lat>)')
  ## ----------------------------------------------------------------------
  ## Author: , Date:  3 Sep 2015, 13:47

  # projects:
  project_list <- unique(pts$PRJ_CD)

  # Load the shoreline and island shape files to provide some context:

  shoreline_file <- gisfiles$shoreline
  if (!file.exists(shoreline_file)) {
    stop(sprintf("Unable to find %s", shoreline_file))
  }
  shoreline <- st_read(gisfiles$shoreline)

  islands_file <- gisfiles$islands
  if (!file.exists(islands_file)) {
    stop(sprintf("Unable to find %s", islands_file))
  }
  islands <- st_read(gisfiles$islands)

  base_map <- ggplot(shoreline) +
    geom_sf(fill = "white", color = "grey") +
    geom_sf(data = islands, fill = "white", color = "grey") +
    theme_bw() +
    xlab("Longitude (\u00B0)") +
    ylab("Latitude (\u00B0)") +
    theme(
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
    )

  for (i in 1:length(project_list)) {
    project_code <- project_list[i]
    fname <- sprintf("%s.jpg", project_code)
    current <- subset(pts, PRJ_CD == project_code, select = c("DD_LON", "DD_LAT"))

    project_map <- base_map + geom_point(
      data = current, size = 2, stroke = 1.5,
      aes(x = DD_LON, y = DD_LAT, ), show.legend = FALSE,
      shape = 21, color = "red"
    )
    jpeg(
      filename = file.path(mapdir, fname), width = 500, height = 500,
      bg = "white", quality = 100
    )
    par(mai = c(0.1, 0.5, 0.5, 0.1))
    print(project_map)
    dev.off()
    print(fname)
  }

  # make the blank map too so it matches the others
  fname <- "BlankMap.jpg"
  jpeg(
    filename = file.path(mapdir, fname), width = 500, height = 500,
    bg = "white", quality = 100
  )
  par(mai = c(0.1, 0.5, 0.5, 0.1))
  print(base_map)
  dev.off()
  print(fname)

  print("Done!")
}
