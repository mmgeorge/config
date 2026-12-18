Map<String, String> resolveTheme(
  Map<String, String> defaults,
  Map<String, String> overrides,
) {
  return {
    ...defaults,
    ...overrides,
    'source': 'user',
  };
}
