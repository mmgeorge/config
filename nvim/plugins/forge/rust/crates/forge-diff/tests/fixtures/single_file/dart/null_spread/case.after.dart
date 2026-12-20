List<String> makeLabels(List<String>? tags, List<String> footer) {
  return [
    'Featured',
    ...?tags,
    ...footer,
  ];
}
