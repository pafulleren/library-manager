// Detects the optional Android WebView JS bridge (injected by MainActivity).
export function has_android_bridge() {
  return typeof globalThis.AndroidBridge?.openSettings === "function";
}

export function open_android_settings() {
  globalThis.AndroidBridge?.openSettings?.();
}
