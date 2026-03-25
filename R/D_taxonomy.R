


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
