/* SPDX-License-Identifier: GPL-3.0-or-later */

const assert = require("node:assert/strict");
const test = require("node:test");
const labelIssue = require("./label-issue.js");

test("ignores free-form issues", () => {
  assert.equal(labelIssue.labelPlan("An issue about Documentation"), null);
});

test("reads the exact selected options and RFC type", () => {
  const body = "### Proposal type\r\n\r\nArchitecture RFC\r\n\r\n" +
    "### Summary\r\n\r\nPackaging or CI\r\n\r\n" +
    "### Affected area\r\n\r\n- Agent adapters\r\n- TRAMP or remote files";
  const plan = labelIssue.labelPlan(body);
  assert.deepEqual([...plan.desired], ["adapters", "tramp", "rfc"]);
  assert.equal(plan.managed.has("packaging"), true);
});

test("reconciles component labels without removing unrelated labels", async () => {
  const changes = [];
  const github = {rest: {issues: {
    get: async () => ({data: {
      body: "### Affected area\n\nAgent Shell integration",
      labels: [{name: "adapters"}, {name: "rfc"}, {name: "bug"}],
    }}),
    getLabel: async () => { throw Object.assign(new Error(), {status: 404}); },
    createLabel: async ({name}) => changes.push(["create", name]),
    addLabels: async ({labels}) => changes.push(["add", ...labels]),
    removeLabel: async ({name}) => changes.push(["remove", name]),
  }}};
  const context = {
    repo: {owner: "Jamie-Cui", repo: "acp-collection.el"},
    payload: {issue: {number: 42}},
  };
  await labelIssue({github, context});
  assert.deepEqual(changes, [
    ["create", "agent-shell"], ["add", "agent-shell"], ["remove", "adapters"],
  ]);
});
