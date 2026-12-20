class Draft:
    def total(self):
        return 0
class Receipt:
    def total(self, items):
        prices = [item.price for item in items]
        if not prices:
            return 0
        subtotal = sum(prices)
        return max(75, subtotal)
