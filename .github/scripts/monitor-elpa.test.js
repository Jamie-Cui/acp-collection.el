/* SPDX-License-Identifier: GPL-3.0-or-later */

const assert = require("node:assert/strict");
const test = require("node:test");
const monitor = require("./monitor-elpa.js");

const marker = "<!-- acp-collection-elpa-compatibility-monitor -->";
const context = {repo: {owner: "Jamie-Cui", repo: "acp-collection.el"}};

function fixtures(previous, testResult = "failure") {
  const calls = [];
  const github = {
    paginate: async () => previous ? [previous] : [],
    rest: {issues: {
      listForRepo() {},
      getLabel: async () => {},
      create: async (params) => calls.push(["create", params]),
      update: async (params) => calls.push(["update", params]),
    }},
  };
  const env = {TEST_RESULT: testResult, REPORT_RESULT: "success", RUN_URL: "https://example.com/run"};
  return {calls, github, env, context};
}

test("creates a monitored issue with the report on the first failure", async () => {
  const setup = fixtures(null);
  setup.env.REPORT_BASE64 = Buffer.from("acp\t0.17.1\t0.18.0").toString("base64");
  await monitor(setup);
  assert.equal(setup.calls[0][0], "create");
  assert.ok(setup.calls[0][1].body.startsWith(marker));
  assert.match(setup.calls[0][1].body, /acp\t0\.17\.1\t0\.18\.0/);
  assert.deepEqual(setup.calls[0][1].labels, ["dependencies"]);
});

test("updates one incident until it recovers", async () => {
  const incident = {body: marker, number: 42, state: "open"};
  const failed = fixtures(incident);
  await monitor(failed);
  assert.equal(failed.calls[0][0], "update");
  assert.equal(failed.calls[0][1].issue_number, 42);

  const passed = fixtures(incident, "success");
  await monitor(passed);
  assert.equal(passed.calls[0][1].state, "closed");
  assert.match(passed.calls[0][1].body, /Recovered in/);
});

test("honors a manual closure until the check recovers", async () => {
  const closed = {body: marker, number: 42, state: "closed"};
  const failed = fixtures(closed);
  await monitor(failed);
  assert.deepEqual(failed.calls, []);

  const recovered = fixtures(closed, "success");
  await monitor(recovered);
  const newFailure = fixtures({...closed, body: recovered.calls[0][1].body});
  await monitor(newFailure);
  assert.equal(newFailure.calls[0][0], "create");
});
