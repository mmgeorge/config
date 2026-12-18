class Feed {
  bool disposed = false;
  List<String> entries = [];

  Future<void> refresh(Future<List<String>> response) async {
    final batch = await response;
    entries = batch;
  }
}
