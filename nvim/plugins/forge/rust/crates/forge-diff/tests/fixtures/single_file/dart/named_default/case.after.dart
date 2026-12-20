String preview(String title, {int characters = 36}) {
  if (title.length <= characters) return title;
  return title.substring(0, characters);
}

String narrow(String title) => preview(title, characters: 24);
