// The complete catalogue remains usable with scripting disabled.
document.addEventListener("DOMContentLoaded", () => {
  if (location.pathname.endsWith("/guide-zh.html")) {
    document.querySelector("main").lang = "zh-Hant";
  }
  const filters = document.getElementById("model-filters");
  if (!filters) return;
  const name = document.getElementById("model-name");
  const source = document.getElementById("model-source");
  const region = document.getElementById("model-region");
  const period = document.getElementById("model-period");
  const count = document.getElementById("model-count");
  const models = Array.from(document.querySelectorAll("#gm-models tbody tr"), row => ({
    row,
    name: row.cells[0].textContent.trim().toLowerCase(),
    sources: row.cells[1].textContent.trim().split(/,\s*/),
    region: row.cells[2].textContent.trim(),
    min: Number(row.dataset.min),
    max: Number(row.dataset.max),
    pga: row.dataset.pga === "1"
  }));

  function update() {
    const q = name.value.toLowerCase().trim();
    const t = period.valueAsNumber;
    let n = 0;
    for (const m of models) {
      const matches = m.name.includes(q) &&
        (!source.value || m.sources.includes(source.value)) &&
        (!region.value || region.value === m.region) &&
        period.validity.valid &&
        (!period.value || (t === 0 ? m.pga : t >= m.min && t <= m.max));
      m.row.hidden = !matches;
      if (matches) n++;
    }
    count.textContent = !period.validity.valid ? "Enter a nonnegative period." :
      n ? n + " of " + models.length + " functions" : "No matches. Try a different period or region.";
  }

  filters.addEventListener("input", update);
  filters.addEventListener("change", update);
  document.getElementById("model-reset").addEventListener("click", () => {
    name.value = source.value = region.value = period.value = "";
    update();
    name.focus();
  });
  filters.hidden = false;
  update();
});
