// checkModuleInterface : BufferSource, string|null, string -> void
//   Require the expected global export before instantiation, after native compilation.
//   Safari can compile GC modules but fail to reflect their exported reference types.
//   Export names/kinds are independent of those types, so read just that section.
function checkModuleInterface(buffer, expected, name) {
  if (!expected) return;
  const bytes = ArrayBuffer.isView(buffer)
    ? new Uint8Array(buffer.buffer, buffer.byteOffset, buffer.byteLength)
    : new Uint8Array(buffer);
  const marker = new TextEncoder().encode('webracket:module-abi:1:' + expected);
  let position = 0;
  let limit = bytes.length;

  // invalid : -> never
  //   Reject malformed lengths instead of reading outside the supplied byte view.
  function invalid() {
    throw new Error('Invalid WebRacket module export section: ' + name);
  }

  // byte : -> number
  //   Read one byte within the current section.
  function byte() {
    if (position >= limit) invalid();
    return bytes[position++];
  }

  // uint32 : -> number
  //   Read an unsigned LEB128 integer, including valid padded encodings.
  function uint32() {
    let value = 0;
    for (let shift = 0; shift <= 28; shift += 7) {
      const part = byte();
      if (shift === 28 && part > 15) invalid();
      value += (part & 127) * 2 ** shift;
      if (part < 128) return value;
    }
    invalid();
  }

  for (const required of [0, 97, 115, 109, 1, 0, 0, 0]) {
    if (byte() !== required) invalid();
  }
  while (position < bytes.length) {
    const section = byte();
    const length = uint32();
    const end = position + length;
    if (end > bytes.length) invalid();
    if (section !== 7) {
      position = end;
      continue;
    }
    limit = end;
    const count = uint32();
    let found = false;
    for (let i = 0; i < count; ++i) {
      const nameLength = uint32();
      if (nameLength > limit - position) invalid();
      const matches = nameLength === marker.length &&
        marker.every((value, offset) => bytes[position + offset] === value);
      position += nameLength;
      const kind = byte();
      if (kind > 4) invalid();
      uint32(); // The native compiler validates the export index and its type.
      if (matches && kind === 3) found = true;
    }
    if (position !== end) invalid();
    if (found) return;
    break;
  }
  throw new Error('Incompatible WebRacket module interface: ' + name);
}
