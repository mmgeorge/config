List<String> rows(String title, List<String> items) {
  return [
    ...items,
    'Count: ${items.length}',
  ];
}
