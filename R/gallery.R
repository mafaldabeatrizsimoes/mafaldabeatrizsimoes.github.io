# Helpers that turn the CSV files in data/ into galleries.
# Use them in a chunk with the option  #| output: asis

read_data <- function(file) {
  read.csv(file.path("data", file), encoding = "UTF-8", stringsAsFactors = FALSE)
}

get_collection <- function(id) {
  all <- read_data("collections.csv")
  found <- all[all$id == id, ]
  if (nrow(found) != 1) stop("Expected one row for '", id, "' in data/collections.csv")
  found
}

get_looks <- function(id) {
  all <- read_data("looks.csv")
  found <- all[all$collection == id, ]
  if (nrow(found) == 0) stop("No looks for '", id, "' in data/looks.csv")
  missing <- !file.exists(file.path("images", id, found$image))
  if (any(missing)) stop("Photos not found: ", paste(found$image[missing], collapse = ", "))
  found[order(found$look), ]
}

# The text of data/biography.md, wrapped so it can appear on scroll
biography <- function() {
  text <- readLines(file.path("data", "biography.md"), encoding = "UTF-8")
  cat("::: {.biography}\n", text, ":::\n", sep = "\n")
}

# Every look side by side, linking to the collection page
lineup <- function(id) {
  looks <- get_looks(id)
  cat("::: {.lineup}\n")
  cat(sprintf("[![](/images/%s/%s){.nolightbox fig-alt=\"%s\"}](/collections/%s.qmd)\n",
              id, looks$image, looks$description, id), sep = "\n")
  cat(":::\n\n")
}

# Grid of looks with captions; click a photo to enlarge it
look_grid <- function(id) {
  looks <- get_looks(id)
  cat(":::: {.looks}\n")
  cat(sprintf(
    "::: {.look}\n![](/images/%s/%s){.lightbox group=\"%s\" fig-alt=\"%s\"}\n\n**Look %s** %s\n:::\n",
    id, looks$image, id, looks$description, looks$look, looks$description), sep = "\n")
  cat("::::\n\n")
}

# All photos in a subfolder, e.g. images/fw26/backstage
photo_grid <- function(id, folder) {
  files <- list.files(file.path("images", id, folder), pattern = "\\.(jpe?g|png|webp)$",
                      ignore.case = TRUE)
  cat("::: {.photos}\n")
  cat(sprintf("![](/images/%s/%s/%s){.lightbox group=\"%s-%s\" fig-alt=\"%s photo %d\"}\n",
              id, folder, files, id, folder, tools::toTitleCase(folder), seq_along(files)), sep = "\n")
  cat(":::\n\n")
}
