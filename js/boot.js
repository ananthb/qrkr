let saved = null;
try {
  const raw = localStorage.getItem("qrkr");
  if (raw) {
    saved = JSON.parse(raw);
  }
} catch {
  saved = null;
}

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
  const files = selection?.files ?? selection;
  const file = files?.[0];
  if (!file) return;

  const reader = new FileReader();
  reader.addEventListener("load", () => {
    const dataUri = reader.result;
    if (typeof dataUri !== "string") return;

    const image = new Image();
    image.addEventListener("load", () => {
      app.ports.logoLoaded.send({
        name: file.name,
        dataUri,
        width: image.naturalWidth,
        height: image.naturalHeight,
      });
    });
    image.src = dataUri;
  });
  reader.readAsDataURL(file);

  try {
    if (selection && "value" in selection) {
      selection.value = "";
    }
  } catch {}
});

app.ports.downloadPng.subscribe(({ svg, width, height, filename }) => {
  const svgBlob = new Blob([svg], { type: "image/svg+xml;charset=utf-8" });
  const svgUrl = URL.createObjectURL(svgBlob);
  const image = new Image();

  image.addEventListener("load", () => {
    const canvas = document.createElement("canvas");
    canvas.width = width;
    canvas.height = height;
    const ctx = canvas.getContext("2d");

    if (!ctx) {
      URL.revokeObjectURL(svgUrl);
      return;
    }

    ctx.drawImage(image, 0, 0, width, height);
    canvas.toBlob((blob) => {
      URL.revokeObjectURL(svgUrl);
      if (!blob) return;

      const pngUrl = URL.createObjectURL(blob);
      const link = document.createElement("a");
      link.href = pngUrl;
      link.download = filename || "qrkr.png";
      document.body.appendChild(link);
      link.click();
      link.remove();
      setTimeout(() => URL.revokeObjectURL(pngUrl), 1000);
    }, "image/png");
  });

  image.addEventListener("error", () => {
    URL.revokeObjectURL(svgUrl);
  });

  image.src = svgUrl;
});
