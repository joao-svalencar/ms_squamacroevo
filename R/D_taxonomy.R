list <- read.csv(here::here("data", "spplist.csv"))

library(letsRept)

review <- reptCompare(list, filter = "review")
matched <- reptCompare(list, filter = "matched")

# checking unmatched names ------------------------------------------------
sync <- reptSync(review, solveAmbiguity = TRUE, cores = 9)

reptSearch("Apostolepis dimidiata", getRef = TRUE)
reptSearch("Apostolepis albicollaris", getRef = TRUE)
reptSearch("Apostolepis assimilis", getRef = TRUE)
reptSearch("Phalotris concolor", getRef = TRUE)
reptSearch("Trilepida acutirostris", getRef = TRUE)
reptSearch("Mesotes rutilus", getRef = TRUE)

# checking matched names for split ----------------------------------------
split <- reptSplitCheck(matched, pubDate = 2000, cores = 9)

reptSearch("Tropidurus madeiramamore", getRef = TRUE)


# checking SALVE nomenclature ---------------------------------------------

db <- read.csv(here::here("data", "br_squamata_270325.csv"))
length(unique(db$species))

squam <- unique(db$species)

review <- reptCompare(squam, filter = "review")
matched <- reptCompare(squam, filter = "matched")


br_squam_rdb <- reptAdvancedSearch(location = "Brazil", higher = "squamata")

