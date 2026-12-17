# The QML table binds one named column per player and needs both row labels.
chancePlayerTable <- function(players) {
  Map(function(index, values) {
    list(levels = c("p(win 1 point)", "Points gained"), name = paste("", index), values = values)
  }, seq_along(players), players)
}
