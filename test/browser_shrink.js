"use strict";

// Delete contiguous groups, finishing with single deletions. Each trial starts
// in a new context and must fail the same property, including on the final replay.
async function shorten(value, fails) {
  for (let n = value.length; n; n = Math.floor(n / 2)) {
    for (let i = 0; i + n <= value.length;) {
      const smaller = value.slice(0, i).concat(value.slice(i + n));
      if (await fails(smaller)) value = smaller;
      else i += n;
    }
  }
  return value;
}

module.exports = async function shrink(original, failure, replay) {
  const repeats = async example => (await replay(example))?.property === failure.property;
  if (!await repeats(original)) return {example: original, failure, unstable: true};
  const steps = await shorten(original.steps, steps => repeats({...original, steps}));
  const example = {...original, steps};
  for (const step of steps) {
    if (step.history) {
      const trial = history => steps.map(s => s === step ? {history} : s);
      step.history = await shorten(step.history, history =>
        history.length && repeats({...example, steps: trial(history)}));
    }
  }
  if (steps.some(s => s.display === "induction")) {
    // The exercise supplies both the theorem and the definitions it unfolds.
    const source = example.source.replaceAll(/\s+/g, " ");
    if (await repeats({...example, source})) example.source = source;
  } else if (steps.some(s => s.hover)) {
    // Deleting a declaration changes which token ought to be underlined.
    const source = example.source.replaceAll(/ *([={}]) */g, "$1");
    if (source !== example.source && await repeats({...example, source})) example.source = source;
  } else if (example.source) {
    const tokens = example.source.match(/[^\S\n]+|[a-zA-Z_]+|./gsu);
    const smaller = await shorten(tokens, parts =>
      parts.length && repeats({...example, source: parts.join("")}));
    example.source = smaller.join("");
  }
  const last = await replay(example);
  return last?.property === failure.property
    ? {example, failure: last} : {example: original, failure, unstable: true};
};
