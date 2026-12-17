# This file generates (or updates) a minimal test dataset that is added to
# the package for testing (and examples with output for check functions).
# It should be updated after structural changes are made in the FM database
# and the example dataset (of which it is derived) is updated.

library(DBI)
library(dplyr)
library(RSQLite)

unlink("inst/example/testdb/mdb_bosres_test.sqlite")

con_exampledb <- dbConnect(SQLite(), "inst/example/database/mdb_bosres.sqlite")
con_testdb <- dbConnect(SQLite(), "inst/example/testdb/mdb_bosres_test.sqlite")

sqliteCopyDatabase(con_exampledb, con_testdb)

dbDisconnect(con_exampledb)

deadwood <- dbReadTable(con_testdb, "Deadwood")
deadwood[deadwood$ID == 11587, "IntactFragment"] <- NA
deadwood[deadwood$ID == 11626, "IntactFragment"] <- 40
deadwood[deadwood$ID == 11629, "IntactFragment"] <- 30
deadwood[deadwood$ID == 21595, "IntactFragment"] <- 10
deadwood[deadwood$ID == 1, "IntactFragment"] <- 10 # (not wrong)
deadwood[deadwood$ID == 11587, "AliveDead"] <- 11
deadwood[deadwood$ID == 11587, "DecayStage"] <- NA
deadwood[deadwood$ID == 11626, "DecayStage"] <- 17
deadwood[deadwood$ID == 11629, "DecayStage"] <- 16
dbWriteTable(con_testdb, "Deadwood", deadwood, overwrite = TRUE)

deadwood_diameters <- dbReadTable(con_testdb, "Deadwood_Diameters")
deadwood_diameters[deadwood_diameters$IDDeadwood == 11587, "Diameter_mm"] <- 10
dbWriteTable(
  con_testdb, "Deadwood_Diameters", deadwood_diameters, overwrite = TRUE
)

herblayer <- dbReadTable(con_testdb, "Herblayer")
herblayer[herblayer$ID == 119, "Coverage"] <- NA
herblayer[herblayer$ID == 120, "Coverage"] <- 19
herblayer[herblayer$ID == 119, "Species"] <-
  herblayer[herblayer$ID == 120, "Species"]
herblayer[herblayer$ID == 119, "BrowseIndex"] <- NA
herblayer[herblayer$ID == 120, "BrowseIndex"] <- 130
dbWriteTable(con_testdb, "Herblayer", herblayer, overwrite = TRUE)

plotdetails_1eset <-
  data.frame(
    IDPlots = c(19, 20, 30, 40, 50, 60, 70), ID = 1,
    ForestReserve = c(rep(NA, 5), rep("Everzwijnbad", 2)),
    Date_Dendro_1eSet = c(rep(NA, 5), 1038700800, 1138700800),
    Survey_Trees_YN = c(10, NA, 10, rep(NA, 4)),
    Survey_Vegetation_YN = c(10, rep(NA, 4), 10, NA),
    Survey_Regeneration_YN = c(10, rep(NA, 6))
  )
dbWriteTable(con_testdb, "Plotdetails_1eSet", plotdetails_1eset, append = TRUE)

plots <-
  data.frame(
    ID = c(19, 20, 30, 40, 50, 60, 70), Plottype = c(20, 20, 30, NA, 80, 20, 20)
  )
dbWriteTable(con_testdb, "Plots", plots, append = TRUE)

regeneration <- dbReadTable(con_testdb, "Regeneration")
regeneration[regeneration$IDPlots == 101, "Fieldteam"] <- NA
regeneration[regeneration$IDPlots == 101, "Date"] <- NA
regeneration[regeneration$ID == 155513, "Date"] <- 995088000
dbWriteTable(con_testdb, "Regeneration", regeneration, overwrite = TRUE)

heightclass <-              #same HeightClass as ID 142
  data.frame(
    IDPlots = 101, IDRegeneration = 1, ID = 143:144, HeightClass = c(3000, 2000)
  )
dbWriteTable(con_testdb, "HeightClass", heightclass, append = TRUE)

regspecies <-
  data.frame(
    IDPlots = 101, IDRegeneration = 1, IDHeightClass = 143:144, ID = 150:151,
    Species = c(39, 63), NumberClass = c(1, NA)
  )
dbWriteTable(con_testdb, "RegSpecies", regspecies, append = TRUE)

regspecies_3eset <- dbReadTable(con_testdb, "RegSpecies_3eSet")
regspecies_3eset[
  regspecies_3eset$IDPlots == 101 & regspecies_3eset$IDHeightClass_3eSet == 1,
  "GameDamage_number"
] <- 70
regspecies_3eset[
  regspecies_3eset$IDPlots == 101 & regspecies_3eset$IDHeightClass_3eSet == 3,
  "GameDamage_number"
] <- 20
regspecies_3eset[
  regspecies_3eset$IDPlots == 101 & regspecies_3eset$IDHeightClass_3eSet == 2 &
    regspecies_3eset$ID == 2,
  "NumberClass"
] <- NA
regspecies_3eset[
  regspecies_3eset$IDPlots == 101 & regspecies_3eset$IDHeightClass_3eSet == 2 &
    regspecies_3eset$ID == 2,
  "Number"
] <- 1
regspecies_3eset[
  regspecies_3eset$IDPlots == 101 & regspecies_3eset$IDHeightClass_3eSet == 4 &
    regspecies_3eset$ID == 2,
  "NumberClass"
] <- 2
regspecies_3eset[
  regspecies_3eset$IDPlots == 101 & regspecies_3eset$IDHeightClass_3eSet == 4 &
    regspecies_3eset$ID == 2,
  "Number"
] <- NA
dbWriteTable(con_testdb, "RegSpecies_3eSet", regspecies_3eset, overwrite = TRUE)

vegetation <-
  data.frame(
    IDPlots = c(rep(19, 2), rep(20, 3), rep(60, 2)), ID = c(1, 2, 1:5),
    Total_moss_cover = c(NA, 15, NA, 15, 20, 10, 10),
    Total_herb_cover = c(NA, 15, NA, 15, 20, 10, 10),
    Total_shrub_cover = c(NA, 15, NA, 15, 20, 10, 10),
    Total_tree_cover = c(NA, 15, NA, 15, 20, 10, 10),
    Total_waterlayer_cover = c(NA, NA, NA, 15, 20, 10, 10),
    Total_SoildisturbanceGame = c(NA, NA, NA, 15, 20, 10, 10),
    Date = c(rep(NA, 4), 1436233600, 1022716800, 1122716800)
  )
dbWriteTable(con_testdb, "Vegetation", vegetation, append = TRUE)

shoots <-
  data.frame(
    IDPlots = c(101, 101, 21000, 21000),
    IDTrees = c(11559, 11557, 55, 55),
    ID = c(1, 3, 2, 3),
    XTrees = c(-4.767, -4.767, 153406.01, 153406.01),
    YTrees = c(3.229, 3.229, 161257.186, 161257.186),
    DBH_mm = c(2001, 1, NA, NA), Height_m = c(1, 55, NA, NA),
    IntactSnag = c(11, 11, 10, 12),
    DecayStage_Shoots = c(17, 11, 16, NA),
    AliveDeadShoots = c(12, 11, 12, 12),
    IUFROHght = c(50, 40, 10, NA),
    IUFROVital = c(50, 40, 20, NA),
    IUFROSocia = c(50, 40, 30, NA)
  )
dbWriteTable(con_testdb, "Shoots", shoots, append = TRUE)

shoots_3eset <-
  data.frame(
    IDPlots = 101,
    IDTrees_3eSET = 12,
    ID = c(3, 4),
    XTrees_3eSET = -4.767,
    YTrees_3eSET = 3.229,
    AliveDeadShoots = c(11, NA_integer_)
  )
dbWriteTable(con_testdb, "Shoots_3eSET", shoots_3eset, append = TRUE)

trees <- dbReadTable(con_testdb, "Trees")
trees[trees$ID == 11559, "Y_m"] <- -17.197
trees[trees$ID == 11554, "DBH_mm"] <- 380
trees[trees$ID == 4053, "DBH_mm"] <- 80
trees[trees$ID == 11599, "Y_m"] <- 6
trees[trees$ID == 13, "AliveDead"] <- 12
trees[trees$ID == 13, "DecayStage"] <- 12
trees[trees$ID == 11598, "AliveDead"] <- 12
trees[trees$ID == 11609, "AliveDead"] <- 12
trees[trees$ID == 11609, "IndShtCop"] <- 10
trees[trees$ID == 11609, "CoppiceID"] <- NA
trees[trees$ID == 11608, "AliveDead"] <- 12
trees[trees$ID == 11608, "IndShtCop"] <- 12
trees[trees$ID == 11608, "CoppiceID"] <- 1
trees <- trees %>%
  bind_rows(
    data.frame(
      IDPlots = 101,
      ID = 11600:11604,
      X_m = c(0, 1, 2, NA, NA),
      Y_m = c(0, 1, 2, NA, NA),
      DBH_mm = c(2001, 1, NA, NA, NA),
      Height_m = c(1, 55, NA, NA, NA),
      Species = c(87, 16, 28, NA, NA),
      IntactSnag = c(11, 11, 10, 12, NA),
      AliveDead = c(13, 12, 11, 12, NA),
      IndShtCop = c(13, 12, 10, NA, 11),
      CoppiceID = c(NA, 129, 129, NA, NA),
      IUFROHght = c(60, 10, 40, NA, 50),
      IUFROVital = c(60, 20, 40, NA, 50),
      IUFROSocia = c(60, 30, 40, NA, 50),
      DecayStage = c(18, 16, 12, NA, 17),
      TreeNumber = c(0, 1, 2, NA, NA),
      CommonRemark = c(150, rep(NA, 4))
    )
  )
dbWriteTable(con_testdb, "Trees", trees, overwrite = TRUE)

trees_2eset <- dbReadTable(con_testdb, "Trees_2eset")
trees_2eset[trees_2eset$ID == 42, "AliveDead"] <- 11
trees_2eset[trees_2eset$ID == 42, "DBH_mm"] <- 520
trees_2eset[trees_2eset$ID == 11557, "Species"] <- 16
trees_2eset[trees_2eset$ID == 11557, "X_m"] <- 4.767
trees_2eset[trees_2eset$ID == 11595, "DBH_mm"] <- 10
trees_2eset[trees_2eset$ID == 11595, "Height_m"] <- 2
trees_2eset[trees_2eset$ID == 11598, "AliveDead"] <- 11
trees_2eset[trees_2eset$ID == 11609, "AliveDead"] <- 11
trees_2eset <- trees_2eset %>%
  bind_rows(
    data.frame(
      IDPlots = c(101, 101, 2006),
      ID = 11600:11602,
      X_m = c(rep(-17.197, 2), 0.66),
      Y_m = c(rep(-17.197, 2), -12.596),
      DBH_mm = 90,
      Height_m = 30,
      Species = c(28, 28, 87),
      AliveDead = c(11, 11, 12),
      IndShtCop = 10,
      CoppiceID = NA,
      DecayStage = c(17, 17, 13),
      OldID = c(11559, 1, NA)
    )
  )
dbWriteTable(con_testdb, "Trees_2eSET", trees_2eset, overwrite = TRUE)

trees_3eset <-
  data.frame(
    IDPlots = 101,
    ID = 11603,
    AliveDead = 12
  )
dbWriteTable(con_testdb, "Trees_3eSET", trees_3eset, append = TRUE)

dbDisconnect(con_testdb)
