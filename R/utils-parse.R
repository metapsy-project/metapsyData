# Turn the text columns of a downloaded dataset into numbers where possible.
#
# The datasets use decimal commas ("0,53"), decimal points ("7.5"), or both. A
# column becomes numeric only if every value in it is a number; otherwise all of
# its values stay as they are in the file. The columns in `keep` are never parsed.
#
# readr::parse_number() is not suited for this: with a decimal comma, it takes
# points for thousands separators ("15.46" -> 1546), and it extracts numbers from
# text ("60 to 90 minutes" -> 60).
#
# The Metapsy API follows the same rule (metapsy-api, src/csv.mjs).
parseNumericColumns = function(data,
                               keep = c("study", ".id", "multi_arm1", "multi_arm2",
                                        "dose_arm1", "dose_arm2", "study_time_point",
                                        "doi", "registration_number")){

  number = paste0("^[-+]?([0-9]+[.,]?[0-9]*|[.,][0-9]+)([eE][-+]?[0-9]+)?$",
                  "|^[-+]?Inf$|^NaN$")

  parseColumn = function(x){
    if (is.numeric(x)) return(as.numeric(x))
    # \h also covers non-breaking spaces, which trimws() leaves in place
    value = gsub("^[\\h\\v]+|[\\h\\v]+$", "", as.character(x), perl = TRUE)
    value[value == ""] = NA
    if (all(is.na(value) | grepl(number, value))){
      return(as.numeric(sub(",", ".", value, fixed = TRUE)))
    }
    return(as.character(x))
  }

  parse = !colnames(data) %in% keep
  data[parse] = lapply(data[parse], parseColumn)
  return(data)
}
