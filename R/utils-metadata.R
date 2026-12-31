# Metadata of all released versions of a database, from the copy that the Metapsy
# documentation keeps of its Zenodo records. getData() uses it if Zenodo does not
# answer. The copy is refreshed with each release (see metapsyDocs).
#
# Returns a data.frame with the columns that getData() reads from Zenodo's
# records API, or an empty data.frame if the copy has no such database.
getMetadataCopy = function(conceptdoi,
                           url = "https://docs.metapsy.org/data/zenodo.json"){

  response = httr::GET(url, httr::timeout(60))
  if (httr::status_code(response) != 200){
    stop("HTTP status ", httr::status_code(response))
  }
  records = jsonlite::fromJSON(rawToChar(response[["content"]]))

  # The copy also lists drafts, which are not public
  records = records[records$conceptdoi %in% conceptdoi &
                      records$submitted %in% TRUE, ]

  # The file links in the copy are only valid for the owner of the records
  records$files = Map(function(id, files){
    files$links = data.frame(
      self = paste0("https://zenodo.org/api/records/", id, "/files/",
                    files$filename, "/content"))
    files
  }, records$id, records$files)

  return(records)
}
