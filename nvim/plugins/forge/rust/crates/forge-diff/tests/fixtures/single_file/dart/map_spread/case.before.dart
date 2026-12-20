Map<String, String> resolveTheme(
  Map<String, String> defaults,
  Map<String, String> overrides,
) {
  return {
    ...overrides,
    ...defaults,
    'source': 'user',
  };
}
