extension StopTitle on String {
  String get title {
    final stop = trim();
    if (stop.isEmpty) return 'Unnamed';
    return stop == 'quay' ? 'Quai du Cafe' : stop;
  }
}
