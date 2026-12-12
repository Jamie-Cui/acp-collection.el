/* SPDX-License-Identifier: GPL-3.0-or-later */

const components = {
  "Agent adapters": "adapters",
  "Agent Shell integration": "agent-shell",
  "TRAMP or remote files": "tramp",
  "Tools or permissions": "tools",
  "Packaging or CI": "packaging",
  "Documentation": "documentation",
};

function labelPlan(body = "") {
  const headings = [...body.matchAll(/^### ([^\r\n]+)\r?\n/gm)];
  const sections = new Map(headings.map((entry, index) => [
    entry[1].trim(),
    body.slice(entry.index + entry[0].length, headings[index + 1]?.index).trim(),
  ]));
  const area = sections.get("Affected area");
  if (area === undefined) return null;

  const managed = new Set(Object.values(components));
  const desired = new Set();
  for (const selection of area.split(/\r?\n|, /)) {
    const option = selection.trim().replace(/^[-*]\s+(?:\[[xX]\]\s+)?/, "");
    if (Object.hasOwn(components, option)) desired.add(components[option]);
  }
  if (sections.has("Proposal type")) {
    managed.add("rfc");
    if (sections.get("Proposal type") === "Architecture RFC") desired.add("rfc");
  }
  return {desired, managed};
}

async function ensureLabel(github, repo, name, description = "") {
  const parameters = {...repo, name};
  try {
    await github.rest.issues.getLabel(parameters);
    return;
  } catch (error) {
    if (error.status !== 404) throw error;
  }
  try {
    await github.rest.issues.createLabel({...parameters, color: "c5def5", description});
  } catch (error) {
    if (error.status !== 422) throw error;
    // Another workflow run may have created the label since the lookup.
    await github.rest.issues.getLabel(parameters);
  }
}

async function labelIssue({github, context}) {
  const request = {...context.repo, issue_number: context.payload.issue.number};
  const {data: issue} = await github.rest.issues.get(request);
  const plan = labelPlan(issue.body || "");
  if (!plan) return;

  const current = new Set(issue.labels.map((label) => label.name));
  const add = [...plan.desired].filter((label) => !current.has(label));
  for (const name of add) await ensureLabel(github, context.repo, name);
  if (add.length) await github.rest.issues.addLabels({...request, labels: add});

  for (const name of current) {
    if (plan.managed.has(name) && !plan.desired.has(name)) {
      await github.rest.issues.removeLabel({...request, name});
    }
  }
}

module.exports = labelIssue;
module.exports.ensureLabel = ensureLabel;
module.exports.labelPlan = labelPlan;
