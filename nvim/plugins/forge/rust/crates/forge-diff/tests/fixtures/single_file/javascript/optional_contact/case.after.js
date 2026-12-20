export function envelope(parcel) {
  return {
    from: parcel.sender.email,
    to: parcel.recipient?.email,
    reference: parcel.id,
  }
}
