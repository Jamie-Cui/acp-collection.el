/* SPDX-License-Identifier: GPL-3.0-or-later */

const {ensureLabel} = require("./label-issue.js");
const marker = "<!-- acp-collection-elpa-compatibility-monitor -->";
const recovered = "<!-- acp-collection-elpa-monitor: recovered -->";

module.exports = async function monitor({github, context, env}) {
  const repo = context.repo;
  const issues = github.rest.issues;
  const previous = (await github.paginate(issues.listForRepo, {
    ...repo, labels: "dependencies", state: "all", per_page: 100,
  })).find((issue) => !issue.pull_request && issue.body?.startsWith(marker));
  const passing = env.TEST_RESULT === "success" && env.REPORT_RESULT === "success";
  const incident = previous && !previous.body.includes(recovered) ? previous : null;

  if (passing) {
    if (incident) {
      await issues.update({
        ...repo, issue_number: incident.number, state: "closed", state_reason: "completed",
        body: `${incident.body}\n\n${recovered}\n\nRecovered in [this workflow run](${env.RUN_URL}).`,
      });
    }
    return;
  }

  // Leave a manually closed incident closed until a succeeding run resolves it.
  if (incident?.state === "closed") return;

  const report = Buffer.from(env.REPORT_BASE64 || "", "base64").toString("utf8").trimEnd();
  const body = [
    marker, "", "The scheduled dependency check failed.", "",
    `- Test workflow: ${env.TEST_RESULT}`,
    `- Dependency report: ${env.REPORT_RESULT}`,
    `- [Workflow run](${env.RUN_URL})`, "",
    report ? `\`\`\`text\n${report}\n\`\`\`` : "See the workflow logs for the dependency report.",
  ].join("\n");
  if (incident) {
    await issues.update({...repo, issue_number: incident.number, body});
  } else {
    await ensureLabel(github, repo, "dependencies", "Package dependency updates and compatibility");
    await issues.create({
      ...repo, title: "Automated ELPA dependency check failed", body, labels: ["dependencies"],
    });
  }
};
