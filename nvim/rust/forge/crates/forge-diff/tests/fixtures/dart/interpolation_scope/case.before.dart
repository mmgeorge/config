class Notice {
  final String code;
  Notice(this.code);

  Map<String, String> details(String code) {
    final id = this.code;
    return {'code': '$id:$code'};
  }
}
