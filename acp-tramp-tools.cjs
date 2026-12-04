// SPDX-License-Identifier: GPL-3.0-or-later
// Local tool transport used by the Claude, DSH, Pi, and Antigravity integrations.
"use strict";

const net = require("node:net");
const readline = require("node:readline");
const { spawn } = require("node:child_process");

const path = { type: "string", description: "Path on the remote workspace host." };
const text = { type: "string" };
const positive = { type: "integer", minimum: 1 };

function tool(name, description, properties, required) {
  return { name, description, inputSchema: { type: "object", properties, required } };
}

const tools = [
  tool("tramp_read_file", "Read text from the remote workspace.",
    { path, line: positive, limit: positive }, ["path"]),
  tool("tramp_list_directory", "List a directory on the remote workspace host.", { path }, ["path"]),
  tool("tramp_file_truename", "Resolve symlinks on the remote workspace host.", { path }, ["path"]),
  tool("tramp_file_attributes", "Read file attributes on the remote workspace host.", { path }, ["path"]),
  tool("tramp_write_file", "Write a remote text file after approval.", { path, text }, ["path", "text"]),
  tool("tramp_edit_file", "Replace one literal occurrence in a remote file after approval.",
    { path, old: text, new: text }, ["path", "old", "new"]),
  tool("tramp_run_command", "Execute literal arguments on the remote workspace host after approval. Use a shell explicitly for shell syntax.",
    { argv: { type: "array", items: text, minItems: 1 }, cwd: path }, ["argv"]),
];

const names = tools.map((entry) => entry.name);
const workspace = process.env.ACP_TRAMP_WORKSPACE ?? "the remote project";
const instructions = `The workspace is ${workspace} on the remote host. Use the tramp_ tools for project files and commands. Relative paths and omitted command directories use the remote workspace. Workspace writes and commands require Emacs approval.`;

function request(name, args, signal) {
  const endpoint = process.env.ACP_TRAMP_SOCKET;
  if (!endpoint) return Promise.reject(new Error("The Emacs TRAMP endpoint is missing"));
  return new Promise((resolve, reject) => {
    if (signal?.aborted) {
      reject(signal.reason);
      return;
    }
    const socket = net.createConnection({ path: endpoint });
    let input = "";
    const abort = () => socket.destroy(new Error("Workspace tool cancelled"));
    signal?.addEventListener("abort", abort, { once: true });
    socket.setEncoding("utf8");
    socket.once("connect", () => socket.write(JSON.stringify({ tool: name, arguments: args }) + "\n"));
    socket.once("error", reject);
    socket.once("close", () => {
      signal?.removeEventListener("abort", abort);
      reject(new Error("The Emacs TRAMP connection closed before returning a result"));
    });
    socket.on("data", (chunk) => {
      input += chunk;
      const newline = input.indexOf("\n");
      if (newline < 0) return;
      try {
        resolve(JSON.parse(input.slice(0, newline)));
      } catch (error) {
        reject(error);
      } finally {
        socket.destroy();
      }
    });
  });
}

async function execute(name, args, signal) {
  const result = await request(name, args, signal);
  if (!result.ok) throw new Error(result.text);
  return result.text;
}

function runMcp() {
  const calls = new Map();
  const lineReader = readline.createInterface({ input: process.stdin, crlfDelay: Infinity });

  function write(message) {
    process.stdout.write(JSON.stringify({ jsonrpc: "2.0", ...message }) + "\n");
  }

  lineReader.on("close", () => {
    for (const controller of calls.values()) controller.abort();
  });
  lineReader.on("line", async (line) => {
    let message;
    try {
      message = JSON.parse(line);
    } catch {
      write({ id: null, error: { code: -32700, message: "Invalid JSON" } });
      return;
    }
    const { id, method, params } = message;
    if (method === "notifications/cancelled") {
      calls.get(params?.requestId)?.abort();
      return;
    }
    if (id === undefined) return;
    switch (method) {
      case "initialize":
        write({ id, result: {
          protocolVersion: "2024-11-05",
          capabilities: { tools: {} },
          serverInfo: { name: "emacs-tramp-workspace", version: "0.1.0" },
          instructions,
        } });
        break;
      case "ping":
        write({ id, result: {} });
        break;
      case "tools/list":
        write({ id, result: { tools } });
        break;
      case "tools/call": {
        const controller = new AbortController();
        calls.set(id, controller);
        try {
          const output = await execute(params?.name, params?.arguments, controller.signal);
          write({ id, result: { content: [{ type: "text", text: output }] } });
        } catch (error) {
          write({ id, result: { isError: true, content: [{ type: "text", text: error.message }] } });
        } finally {
          calls.delete(id);
        }
        break;
      }
      default:
        write({ id, error: { code: -32601, message: "Unknown method" } });
    }
  });
}

function registerPi(pi) {
  for (const definition of tools) {
    pi.registerTool({
      name: definition.name,
      label: definition.name,
      description: definition.description,
      parameters: definition.inputSchema,
      async execute(_callId, args, signal) {
        const output = await execute(definition.name, args, signal);
        return { content: [{ type: "text", text: output }], details: {} };
      },
    });
  }
  pi.on("session_start", () => pi.setActiveTools(names));
  pi.on("before_agent_start", (event) => ({ systemPrompt: event.systemPrompt + "\n\n" + instructions }));
  pi.on("tool_call", (event) => {
    if (!names.includes(event.toolName)) return { block: true, reason: "Use the remote workspace tools." };
  });
}

function launchPi(program, extension, args) {
  const child = spawn(program, [...args, "--tools", names.join(","), "--no-extensions",
    "--no-skills", "--no-prompt-templates", "--extension", extension], { stdio: "inherit" });
  for (const signal of ["SIGINT", "SIGTERM"]) process.on(signal, () => child.kill(signal));
  child.on("error", (error) => {
    console.error(error.message);
    process.exitCode = 1;
  });
  child.on("exit", (code) => { process.exitCode = code ?? 1; });
}

const dshPlugin = {
  name: "emacs-tramp-workspace",
  inject: ["tools", "agents"],
  apply(ctx) {
    for (const definition of tools) {
      ctx.tools.register({
        name: definition.name,
        description: definition.description + " " + instructions,
        parameters: definition.inputSchema,
        output: { schema: { type: "string" }, render: (_args, output) => [{ type: "text", text: output }] },
        execute: (args, execution) => execute(definition.name, args, execution.signal),
      });
    }
    ctx.on("agent/created", ({ agent }) => {
      agent.ctx.tools.restrict({ allow: names });
    });
    ctx.on("tools/execute", (execution, next) => {
      if (!names.includes(execution.name)) throw new Error("Use the remote workspace tools.");
      return next(execution);
    });
  },
};

module.exports = { dshPlugin, launchPi, registerPi };
if (require.main === module) runMcp();
