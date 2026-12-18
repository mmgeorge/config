adjust_cost <- function(lines, fee) {
  list(
    fee = lines$fee,
    total = lines$price + lines$fee + fee
  )
}
