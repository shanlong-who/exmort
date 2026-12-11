// Resolve large data URLs to local blobs during the user's download click.
document.addEventListener("click", (event) => {
  const link = event.target.closest("a[data-em-file-link]");
  if (!link) return;
  const data = link.getAttribute("href").match(/^data:([^;]+);base64,(.+)$/);
  if (!data) return;

  const bytes = Uint8Array.from(atob(data[2]), (character) => character.charCodeAt(0));
  const url = URL.createObjectURL(new Blob([bytes], { type: data[1] }));
  link.href = url;
  setTimeout(() => {
    if (link.href === url) link.href = data[0];
    URL.revokeObjectURL(url);
  }, 30000);
}, true);
