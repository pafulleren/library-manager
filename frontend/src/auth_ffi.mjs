// Byte length of a string in UTF-8 (bcrypt's 72-byte limit is in bytes).
export function byte_length(s) {
  return new TextEncoder().encode(s).length;
}
