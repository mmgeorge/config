bool canPack((int, int) stock) => switch (stock) {
  (final have, final need) when have >= need => true,
  _ => false,
};
