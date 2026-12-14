// Uploads the first file selected in an <input type="file"> element to
// POST /api/books/upload with the required X-Requested-With CSRF header.
export function upload_from_input(inputId, onResult) {
  const el = document.getElementById(inputId);
  if (!el || !el.files || el.files.length === 0) {
    onResult(0, JSON.stringify({ error: "Select an EPUB file first." }));
    return;
  }
  const file = el.files[0];
  const form = new FormData();
  form.append("file", file, file.name);
  fetch("/api/books/upload", {
    method: "POST",
    headers: { "X-Requested-With": "library-manager" },
    body: form,
    credentials: "same-origin",
  })
    .then(async (res) => {
      const text = await res.text();
      if (res.ok) el.value = "";
      onResult(res.status, text);
    })
    .catch(() => {
      onResult(0, JSON.stringify({ error: "Network error while uploading." }));
    });
}
