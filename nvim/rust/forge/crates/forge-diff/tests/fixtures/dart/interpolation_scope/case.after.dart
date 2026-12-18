class Notice {
  final String code;
  Notice(this.code);

  Map<String, String> details(String locale) {
    final id = this.code;
    return {'code': '$id:$locale'};
  }
}
