adjust_cost <- function(lines, surcharge) {
  list(
    fee = lines$fee,
    total = lines$price + lines$fee + surcharge
  )
}
