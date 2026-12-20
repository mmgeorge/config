int total(int base, int guests) {
  if (guests == 0) return base;
  final service = guests * 3;
  return base + service;
}
