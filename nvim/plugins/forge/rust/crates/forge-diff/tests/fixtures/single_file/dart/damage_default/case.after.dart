const retryLimit = 20;

String retryMessage(String? reason) {
  return reason ?? 'Retry aborted';
}
