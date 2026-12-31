// Runs Insight Maker models in Insight Maker's own engine. Called by insightmaker_models.R:
//   deno run ... insightmaker_engine.mjs <folder of the engine> <time points> <model files>
// Writes one JSON line per model: its settings, and the values of all elements.
const [engine, points, ...files] = Deno.args;
const { loadInsightMaker } = await import(`file:///${engine}/src/api/Model.js`);

// JSON has no NaN and Infinity, so these become text
const number = (x) => typeof x === "boolean" ? Number(x) : Number.isFinite(x) ? x : String(x);

for (const file of files) {
  const result = { model: file.split("/").pop().replace(".InsightMaker", "") };
  try {
    const xml = Deno.readTextFileSync(file)
      .replace(/<\?xml[^>]*>|<header [^>]*>/g, "")
      .replace(/\\n/g, "&#xa;")
      .replace(/<(\/?)insightmakermodel>/g, "<$1InsightMakerModel>");
    const model = loadInsightMaker(xml);
    result.method = model.algorithm;
    result.dt = model.timeStep;
    // sdbuildR does not keep stocks from going below zero, which the importer reports
    for (const stock of model.findStocks()) stock.nonNegative = false;
    const simulation = model.simulate();
    const times = simulation.times();
    // Evenly spread over the simulation, with the first and the last
    const last = times.length - 1;
    const n = Math.min(points - 1, last);
    const keep = Array.from({ length: n + 1 }, (_, i) => Math.round(i * last / n));
    result.times = keep.map((i) => times[i]);
    const elements = [
      ...model.findStocks(), ...model.findFlows(), ...model.findVariables(), ...model.findConverters(),
    ];
    result.elements = elements.map((element) => {
      const values = simulation.series(element);
      return { id: String(element._node.id), values: keep.map((i) => number(values[i])) };
    });
  } catch (error) {
    result.error = String(error.message || error);
  }
  console.log(JSON.stringify(result));
}
