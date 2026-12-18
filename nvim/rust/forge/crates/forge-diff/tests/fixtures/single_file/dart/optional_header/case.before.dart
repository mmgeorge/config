List<String> rows(String title, List<String> items) {
  return [
    if (title.isNotEmpty) title,
    ...items,
    'Count: ${items.length}',
  ];
}
