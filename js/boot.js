let saved = null;
try {
  saved = JSON.parse(localStorage.getItem("qrkr") || "null");
} catch {}

const app = Elm.Ui.Main.init({
  node: document.getElementById("root"),
  flags: {
    origin: window.location.origin,
    search: window.location.search,
    saved,
  },
});

app.ports.copyText.subscribe((text) => {
  navigator.clipboard.writeText(text).catch(() => {});
});

app.ports.saveSettings.subscribe((value) => {
  try {
    localStorage.setItem("qrkr", JSON.stringify(value));
  } catch {}
});

app.ports.fileSelected.subscribe((selection) => {
  const file = (selection?.files ?? selection)?.[0];
  if (!file) return;

  const reader = new FileReader();
  reader.onload = async () => {
    const dataUri = reader.result;
    if (typeof dataUri !== "string") return;

    const image = new Image();
    image.src = dataUri;
    try {
      await image.decode();
    } catch {
      return;
    }

    app.ports.logoLoaded.send({
      name: file.name,
      dataUri,
      width: image.naturalWidth,
      height: image.naturalHeight,
    });
  };
  reader.readAsDataURL(file);

  try {
    if (selection && "value" in selection) selection.value = "";
  } catch {}
});

app.ports.downloadPng.subscribe(async ({ svg, width, height, filename }) => {
  const svgUrl = URL.createObjectURL(
    new Blob([svg], { type: "image/svg+xml;charset=utf-8" }),
  );
  try {
    const image = new Image();
    image.src = svgUrl;
    await image.decode();

    const canvas = document.createElement("canvas");
    canvas.width = width;
    canvas.height = height;
    const ctx = canvas.getContext("2d");
    if (!ctx) return;
    ctx.drawImage(image, 0, 0, width, height);

    const blob = await new Promise((resolve) => canvas.toBlob(resolve, "image/png"));
    if (!blob) return;

    const pngUrl = URL.createObjectURL(blob);
    const link = document.createElement("a");
    link.href = pngUrl;
    link.download = filename || "qrkr.png";
    document.body.appendChild(link);
    link.click();
    link.remove();
    setTimeout(() => URL.revokeObjectURL(pngUrl), 1000);
  } catch {
  } finally {
    URL.revokeObjectURL(svgUrl);
  }
});
