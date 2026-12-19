const minimum = 10
const bins = [2, 13, 5, 27]
const peaks = bins
  .filter(level => level >= minimum)
  .(level => level * 2)
  .join(", ")
