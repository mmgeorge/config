const minimum = 20
const bins = [2, 13, 5, 27]
const peaks = bins
  .filter(level => level >= minimum)
  .map(level => level * 2)
  .join(", ")
