# Actual production CSV loader and route selector; no model or provider activity.
args <- commandArgs(trailingOnly = TRUE)
source('content/post/shared/prediction_csv.R')
expressions <- as.list(parse(args[[1]]))
for (name in c('read_weekend_schedule', 'validate_weekend_routes',
               'determine_race_type_key', 'race_types')) {
  selected <- Filter(function(x) is.call(x) && identical(x[[1]], as.name('<-')) &&
                     identical(x[[2]], as.name(name)), expressions)
  stopifnot(length(selected) == 1L)
  eval(selected[[1]])
}
path <- tempfile(fileext = '.csv')
writeLines(c('Date,Race_Date,Sex,City,Distance,Technique,MS',
  '12/12/2026,12/12/2026,M,Davos,Sprint,F,0',
  '12/12/2026,12/13/2026,M,Davos,5,F,1',
  '12/12/2026,12/12/2026,L,Davos,Sprint,F,0',
  '12/12/2026,12/13/2026,L,Davos,5,F,1'), path)
# Witness the actual prior type-inference defect, then exercise the fixed loader.
stopifnot(is.logical(read.csv(path, stringsAsFactors = FALSE)$Technique))
schedule <- read_weekend_schedule(path)
stopifnot(is.character(schedule$Technique), identical(schedule$Technique, rep('F', 4)),
  identical(validate_weekend_routes(schedule),
            c('Sprint_F', 'Distance_F_Ms', 'Sprint_F', 'Distance_F_Ms')))
for (sex in c('M', 'L')) stopifnot(identical(validate_weekend_routes(schedule[schedule$Sex == sex, ]),
                                           c('Sprint_F', 'Distance_F_Ms')))
fails <- function(x) inherits(tryCatch(validate_weekend_routes(x), error = function(e) e), 'error')
bad <- schedule; bad$Technique <- FALSE; stopifnot(fails(bad))
bad <- schedule; bad$Technique[1] <- 'FALSE'; stopifnot(fails(bad))
bad <- schedule; bad$MS[1] <- 3; stopifnot(fails(bad))
bad <- schedule; bad$Sex[1] <- 'X'; stopifnot(fails(bad))
bad <- schedule; bad$Technique[1] <- NA_character_; stopifnot(fails(bad))
# The unchanged selector still handles Classic and mixed-technique routes.
bad <- schedule; bad$Technique <- 'C'; stopifnot(identical(validate_weekend_routes(bad),
  c('Sprint_C', 'Distance_C_Ms', 'Sprint_C', 'Distance_C_Ms')))
bad <- schedule[2, ]; bad$Technique <- 'P'; stopifnot(identical(validate_weekend_routes(bad), 'Distance_Ms'))
if (length(args) > 1L) {
  actual <- read_weekend_schedule(args[[2]])
  stopifnot(nrow(actual) == 4L,
            identical(sort(validate_weekend_routes(actual)),
                      sort(c('Sprint_F', 'Sprint_F', 'Distance_F_Ms', 'Distance_F_Ms'))))
}
unlink(path)
cat('Production all-F CSV → both-sex four-route admission and invalid-input pre-fit rejection PASS\n')
