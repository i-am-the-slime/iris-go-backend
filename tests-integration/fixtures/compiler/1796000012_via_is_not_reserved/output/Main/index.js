export function via($record) {
  const via$1 = $record.via;
  return via$1 + (1 | 0) | 0;
}
export function viaType(via$1) {
  const via_ = via$1;
  return via_;
}
export const viaRecord = { via: via({ via: 1 | 0 }) };
export const viaLabel = viaRecord.via;
