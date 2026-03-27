library(letsRept)

review <- reptCompare(list_simple$species, filter = "review")
matched <- reptCompare(list_simple$species, filter = "matched")

# checking unmatched names ------------------------------------------------
sync <- reptSync(review, solveAmbiguity = TRUE, cores = 9)
table(sync$status)

# solving "not_found" -----------------------------------------------------
reptTidySyn(sync, filter = "not_found")

sync$RDB[sync$query=="Dactyloa neglecta"] <- "Anolis neglectus"
sync$status[sync$query=="Dactyloa neglecta"] <- "updated"

table(sync$status)

# merging original query and reviewed nomenclature ------------------------

matched <- data.frame(query=matched, RDB=matched, status = "up_to_date")
rdb <- rbind(sync, matched)

list_review <- merge(rdb, list_simple, by.x="query",by.y="species")

head(list_review)

write.table(list_review, here::here("data", "processed", "lists", "salve-squamata-taxonomy.txt"),
            fileEncoding = "UTF8",
            sep= "\t",
            row.names = FALSE)
