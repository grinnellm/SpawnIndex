# R packages
library(tibble)
library(readr)
library(sf)
library(dplyr)
library(here)

# Stock assessment regions (SARs)
regions <- read_csv(
  I(
    "SAR, Region, RegionName, Type
    1, HG, Haida Gwaii, Major
    2, PRD, Prince Rupert District, Major
    3, CC, Central Coast, Major
    4, SoG, Strait of Georgia, Major
    5, WCVI, West Coast of Vancouver Island, Major
    6, A27, Area 27, Minor
    7, A2W, Area 2 West, Minor
    8, JS, Johnstone Strait, Special
    9, A10, Area 10, Special"
  ),
  col_types = cols("d", "c", "c", "c")
)
save(regions, file = here("data", "regions.RData"), version = 2)

# Parameter values
pars <- list(
  conversion = list(omega = 200000, female = 0.5),
  sok = list(
    nu = 0.12, upsilon = (19.73 - 6.53) / 100, egg_weight = 2.38 * 10^-6
  ),
  surface = list(alpha = 14.698, beta = 212.218),
  macrocystis = list(
    xi = 0.073, gamma = 0.673, delta = 0.932, epsilon = 0.703
  ),
  understory = list(
    varphi = 340, vartheta = 600.567, varrho = 0.6355, varsigma = 1.413
  ),
  years = list(
    survey = 1928, complete = 1937, assess = 1951, nine_cats = 1969,
    layers = 1979, dive = 1988
  )
)
save(pars, file = here("data", "pars.RData"), version = 2)

# Intensity categories
intensity <- tibble(
  Intensity = 1:9,
  Description = c(
    "Very light", NA, "Light", NA, "Medium", NA, "Heavy", NA, "Very heavy"
  ),
  Layers = c(
    0.5529, 0.9444, 1.3360, 2.1496, 2.9633, 4.1318, 5.3002, 6.5647, 7.8291
  )
)
save(intensity, file = here("data", "intensity.RData"), version = 2)

# Algae coefficients
algae_coefs <- tibble(
  AlgaeName = c(
    "Grasses", "Grunge", "Kelp (flat)", "Kelp (standing)", "Leafy algae",
    "Rockweed", "Sargassum", "Stringy algae"
  ),
  AlgType = c("GR", "GG", "KF", "KS", "LA", "RW", "SM", "SA"),
  Coef = c(0.9715, 1.0000, 0.9119, 1.1766, 0.6553, 0.7793, 1.1766, 1.0000)
)
save(algae_coefs, file = here("data", "algae_coefs.RData"), version = 2)

# Understory spawn width correction factors
under_width_facs <- read_csv(
  I(
    "Year, HG, PRD, CC, SoG, WCVI, A27, A2W
     2003, 1, 1.075, 1.075, 1.075, 1.075, 1.075, 1
     2004, 1, 1.075, 1.075, 1.075, 1.075, 1.075, 1
     2005, 1, 1.075, 1.075, 1.075, 1.075, 1.075, 1
     2006, 1, 1.075, 1.075, 1.075, 1.075, 1.075, 1
     2007, 1, 1.075, 1.075, 1.075, 1.075, 1.075, 1
     2008, 1, 1.075, 1.075, 1.075, 1.075, 1.075, 1
     2009, 1.15, 1.075, 1.075, 1.075, 1.075, 1.075, 1.15
     2010, 1.15, 1.075, 1.075, 1.075, 1.075, 1.075, 1.15
     2011, 1.15, 1.075, 1.075, 1.075, 1.075, 1.075, 1.15
     2012, 1.15, 1.075, 1.075, 1.075, 1.075, 1.075, 1.15
     2013, 1.15, 1.15, 1.075, 1.075, 1.075, 1, 1.15
     2014, 1.15, 1.15, 1, 1, 1, 1, 1.15"
  ),
  col_types = cols("d", "d", "d", "d", "d", "d", "d", "d")
)
save(
  under_width_facs,
  file = here("data", "under_width_facs.RData"), version = 2
)

# Section polygons (transform to LL)
sections <- st_read(
  dsn = here("data-raw", "Sections"), layer = "HerringSections",
  quiet = TRUE
) %>%
  select(Section, geometry) %>%
  st_transform(crs = "+proj=longlat +datum=WGS84")
save(sections, file = here("data", "sections.RData"), version = 2)

# Database information
database_info <- list(
  area_loc = list(
    schema = "Location",
    tables = list(sections = "Sections", locations = "Location"),
    columns = list(
      sections = c("SAR", "Section"),
      locations = c(
        "Loc_Code", "Location", "StatArea", "Section", "Bed",
        "Location_Latitude", "Location_Longitude"
      )
    )
  ),
  bio_loc = list(
    schema = "Biosample",
    tables = list(samples = "sample", fish = "fish"),
    columns = list(
      samples = c(
        "season", "loc_code", "Set_Longitude", "Set_Latitude", "isamp", "month",
        "Representative_Set", "source_code", "gear_code"
      ),
      fish = c(
        "season", "isamp", "fish", "len", "wgt", "sex_alpha", "mat_code",
        "age", "dual_age", "gonad_len", "gonad_wgt"
      )
    )
  ),
  catch_loc = list(
    schema = "Catch",
    tables = list(
      tab_catch = "tCatchData", hail_catch = "HailCatch",
      sok_catch = "SpawnOnKelp"
    ),
    columns = list(
      tab_catch = c(
        "Season", "LocationCode", "GearCode", "DisposalCode", "Catch", "Date"
      ),
      hail_catch = c(
        "Active", "Season", "Section", "GearCode", "DisposalCode", "CatchTons"
      ),
      sok_catch = c(
        "Season", "Section", "GearCode", "DisposalCode", "ProductLanded"
      )
    )
  ),
  width_loc = list(
    schema = "Location",
    tables = list(
      region_std = "RegionStd", section_std = "SectionStd", pool_std = "PoolStd"
    ),
    columns = list(
      region_std = c("REGION", "WIDMED"),
      section_std = c("SECTION", "WIDMED"),
      pool_std = c("SECTION", "BED", "WIDMED")
    )
  ),
  surf_loc = list(
    schema = "Spawn",
    tables = list(surface = "Surface", all_spawn = "AllSpawn"),
    columns = list(
      surface = c(
        "Loc_Code", "Spawn_Number", "Year", "Lay_Grass", "Grass_Percent",
        "Lay_Rockweed", "Rockweed_Percent", "Lay_Kelp", "Kelp_Percent",
        "Lay_Brown_Algae", "Brown_Algae_Percent", "Lay_Leafy_Red",
        "Leafy_Red_Percent", "Lay_Stringy_Red", "Stringy_Red_Percent",
        "Lay_Rock", "Rock_Percent", "Lay_Other", "Other_Percent", "Intensity"
      ),
      all_spawn = c(
        "Loc_Code", "Spawn_Number", "Width", "Method", "Year", "Length"
      )
    )
  ),
  macro_loc = list(
    schema = "Spawn",
    tables = list(
      all_spawn = "AllSpawn", plants = "MacPlant", transects = "Mactrans"
    ),
    columns = list(
      all_spawn = c(
        "Loc_Code", "Spawn_Number", "Length_Macrocystis", "Method", "Year",
        "Length"
      ),
      plants = c("Loc_Code", "Spawn_Number", "Year", "Transect", "Mature"),
      transects = c(
        "Loc_Code", "Spawn_Number", "Transect", "Year", "Height", "Width",
        "Layers"
      )
    )
  ),
  under_loc = list(
    schema = "Spawn",
    tables = list(
      all_spawn = "AllSpawn", alg_trans = "VegTrans", stations = "Stations",
      algae = "vegetation"
    ),
    columns = list(
      all_spawn = c(
        "Loc_Code", "Spawn_Number", "Length_Vegetation", "Method", "Year",
        "Length"
      ),
      alg_trans = c(
        "Year", "Loc_Code", "Spawn_Number", "Quadrat_Size", "Width_Recorded",
        "Transect"
      ),
      stations = c(
        "Loc_Code", "Spawn_Number", "Layers_Bottom", "Year", "Percent_Bottom",
        "Transect", "Station"
      ),
      algae = c(
        "Loc_Code", "Spawn_Number", "Type_Vegetation", "Layers_Vegetation",
        "Year", "Percent_Vegetation", "Transect", "Station"
      )
    )
  ),
  all_loc = list(
    schema = "Spawn",
    tables = list(all_spawn = "Allspawn", stations = "Stations"),
    columns = list(
      all_spawn = c(
        "Loc_Code", "Spawn_Number", "Start", "[End]", "Method", "Year",
        "Length", "Width"
      ),
      stations = c("Loc_Code", "Spawn_Number", "Depth", "Year")
    )
  )
)
save(database_info, file = here("data", "database_info.RData"), version = 2)
