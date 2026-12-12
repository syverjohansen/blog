source('content/post/shared/prediction_csv.R')
root <- tempfile(); dir.create(root)
write_fixture <- function(name, lines) {
  path <- file.path(root, name); writeLines(lines, path); path
}
single <- write_fixture('single.csv', c('ID,Technique,Sex,Flag,Value', '7,F,F,F,1.25'))
old <- read.csv(single, stringsAsFactors = FALSE)
fixed <- read_prediction_csv(single, stringsAsFactors = FALSE)
stopifnot(is.logical(old$Technique), identical(fixed$Technique, 'F'),
          identical(fixed$Sex, 'F'), identical(fixed$Flag, old$Flag),
          identical(fixed$Value, old$Value), identical(fixed$ID, old$ID))
true <- write_fixture('true.csv', c('technique,sex,value', 'T,T,5'))
fixed <- read_prediction_csv(true, stringsAsFactors = FALSE)
stopifnot(identical(fixed$technique, 'T'), identical(fixed$sex, 'T'), fixed$value == 5L)
mixed <- write_fixture('mixed.csv', c('ID,Technique,Sex,Value,Label',
  '7,F,L,1.25,"comma, preserved"', '8,C,M,2.5,other', '9,P,L,NA,last'))
stopifnot(identical(read_prediction_csv(mixed, stringsAsFactors = FALSE),
                    read.csv(mixed, stringsAsFactors = FALSE)))
specified <- read_prediction_csv(single, stringsAsFactors = FALSE,
                                 colClasses = c(ID = 'character', Value = 'numeric'))
stopifnot(identical(specified$ID, '7'), identical(specified$Technique, 'F'), specified$Value == 1.25)
all_character <- read_prediction_csv(single, colClasses = 'character')
stopifnot(all(vapply(all_character, is.character, logical(1))))
limited <- read_prediction_csv(mixed, stringsAsFactors = FALSE, nrows = 1L)
stopifnot(nrow(limited) == 1L, identical(limited$Technique, 'F'))
no_categories <- write_fixture('numbers.csv', c('ID,Value,Flag', '7,2.5,F'))
stopifnot(identical(read_prediction_csv(no_categories, stringsAsFactors = FALSE),
                    read.csv(no_categories, stringsAsFactors = FALSE)))
if (!requireNamespace('readr', quietly = TRUE)) stop('readr required for the supported recap reader test')
old <- readr::read_csv(single, show_col_types = FALSE)
fixed <- read_prediction_readr_csv(single, show_col_types = FALSE)
stopifnot(identical(fixed$Technique, 'F'), identical(fixed$Sex, 'F'),
          identical(fixed$Value, old$Value), identical(fixed$Flag, old$Flag))
specified <- read_prediction_readr_csv(single, show_col_types = FALSE,
    col_types = readr::cols(ID = readr::col_character(), Value = readr::col_double()))
stopifnot(identical(specified$ID, '7'), identical(specified$Technique, 'F'))
unchanged <- read_prediction_readr_csv(mixed, show_col_types = FALSE)
ordinary <- readr::read_csv(mixed, show_col_types = FALSE)
stopifnot(identical(as.data.frame(unchanged), as.data.frame(ordinary)))
# Every supported top-level XC entrypoint must use the same boundary; a new
# direct primitive CSV reader fails this test before model execution.
entrypoints <- list.files('content/post/cross-country/drafts', pattern = '\\.R$', full.names = TRUE)
entrypoints <- entrypoints[!grepl('prototype|position-simulation-test', basename(entrypoints))]
stopifnot(length(entrypoints) >= 17L)
has_primitive <- function(x) {
  if (is.call(x) && is.symbol(x[[1]]) && as.character(x[[1]]) %in% c('read.csv', 'read_csv')) return(TRUE)
  if (is.call(x) && is.call(x[[1]]) && identical(x[[1]][[1]], as.name('::')) &&
      as.character(x[[1]][[3]]) %in% c('read.csv', 'read_csv')) return(TRUE)
  if (is.call(x) || is.expression(x) || is.pairlist(x))
    return(any(vapply(as.list(x), has_primitive, logical(1))))
  FALSE
}
for (entrypoint in entrypoints) {
  text <- paste(readLines(entrypoint, warn = FALSE), collapse = '\n')
  stopifnot(!has_primitive(parse(entrypoint)))
  if (grepl('read_prediction_csv|read_prediction_readr_csv', text))
    stopifnot(grepl('content/post/shared/prediction_csv.R', text, fixed = TRUE))
}
unlink(root, recursive = TRUE)
cat('Shared base/readr literal F/T schema; healthy numeric/flag/row-order parity; all supported XC reader boundaries PASS\n')
