import * as os from 'os';
import * as path from 'path';
import * as vscode from 'vscode';
import {
  LanguageClient,
  LanguageClientOptions,
  ServerOptions,
  TransportKind
} from 'vscode-languageclient/node';
import { extendMarkdownIt } from './markdown';

let client: LanguageClient | undefined;
let clientStart: Promise<void> | undefined;
let outputChannel: vscode.LogOutputChannel | undefined;

export interface CastamExtensionApi {
  extendMarkdownIt: typeof extendMarkdownIt;
}

function expandConfiguredPath(value: string, folder?: vscode.WorkspaceFolder): string {
  let expanded = value.trim();
  if (expanded.startsWith('~/') || expanded === '~') {
    expanded = path.join(os.homedir(), expanded.slice(2));
  }
  if (folder) {
    expanded = expanded.replace(/\$\{workspaceFolder\}/g, folder.uri.fsPath);
  }
  return expanded;
}

function resolveServerPath(): string {
  const workspaceFolder = vscode.workspace.workspaceFolders?.[0];
  const configured = vscode.workspace
    .getConfiguration('castam', workspaceFolder?.uri)
    .get<string>('server.path', 'castam');
  const expanded = expandConfiguredPath(configured, workspaceFolder);
  return expanded || 'castam';
}

function createClient(): LanguageClient {
  const workspaceFolder = vscode.workspace.workspaceFolders?.[0];
  const serverPath = resolveServerPath();

  outputChannel?.appendLine(`Starting Castam language server: ${serverPath} lsp`);

  const serverOptions: ServerOptions = {
    command: serverPath,
    args: ['lsp'],
    transport: TransportKind.stdio,
    options: {
      cwd: workspaceFolder?.uri.fsPath,
      env: process.env
    }
  };

  const clientOptions: LanguageClientOptions = {
    documentSelector: [
      { scheme: 'file', language: 'ctm' },
      { scheme: 'untitled', language: 'ctm' }
    ],
    outputChannel,
    workspaceFolder
  };

  return new LanguageClient(
    'castam',
    'Castam Language Server',
    serverOptions,
    clientOptions
  );
}

async function stopClient(): Promise<void> {
  if (!client) {
    return;
  }
  const current = client;
  client = undefined;
  try {
    await current.stop();
  } catch (error) {
    const message = error instanceof Error ? error.message : String(error);
    outputChannel?.appendLine(`Failed to stop Castam language server: ${message}`);
  }
}

async function startClient(): Promise<void> {
  await stopClient();
  const nextClient = createClient();
  client = nextClient;
  try {
    await nextClient.start();
  } catch (error) {
    const message = error instanceof Error ? error.message : String(error);
    outputChannel?.appendLine(`Failed to start Castam language server: ${message}`);
    if (client === nextClient) {
      client = undefined;
    }
    void vscode.window.showErrorMessage(
      `Castam language server failed to start: ${message}. Set "castam.server.path" to the castam executable.`
    );
  }
}

async function ensureClientStarted(): Promise<void> {
  if (client) {
    return;
  }
  if (!clientStart) {
    clientStart = startClient().finally(() => {
      clientStart = undefined;
    });
  }
  return clientStart;
}

function hasCtmDocument(): boolean {
  return vscode.workspace.textDocuments.some((document) => document.languageId === 'ctm');
}

function computeUnclosedBraceDepth(text: string): number {
  let depth = 0;
  let inString = false;
  let inChar = false;
  let inLineComment = false;
  let inBlockComment = false;
  let escaped = false;

  for (let i = 0; i < text.length; i += 1) {
    const ch = text[i];
    const next = i + 1 < text.length ? text[i + 1] : '';

    if (inLineComment) {
      if (ch === '\n' || ch === '\r') {
        inLineComment = false;
      }
      continue;
    }

    if (inBlockComment) {
      if (ch === '*' && next === '/') {
        inBlockComment = false;
        i += 1;
      }
      continue;
    }

    if (inString) {
      if (escaped) {
        escaped = false;
      } else if (ch === '\\') {
        escaped = true;
      } else if (ch === '"') {
        inString = false;
      }
      continue;
    }

    if (inChar) {
      if (escaped) {
        escaped = false;
      } else if (ch === '\\') {
        escaped = true;
      } else if (ch === "'") {
        inChar = false;
      }
      continue;
    }

    if (ch === '/' && next === '/') {
      inLineComment = true;
      i += 1;
      continue;
    }
    if (ch === '/' && next === '*') {
      inBlockComment = true;
      i += 1;
      continue;
    }
    if (ch === '"') {
      inString = true;
      continue;
    }
    if (ch === "'") {
      inChar = true;
      continue;
    }
    if (ch === '{') {
      depth += 1;
    } else if (ch === '}') {
      depth = Math.max(0, depth - 1);
    }
  }

  return depth;
}

let isAdjustingEnterIndent = false;

function registerBraceAwareEnterIndent(context: vscode.ExtensionContext): void {
  context.subscriptions.push(
    vscode.workspace.onDidChangeTextDocument(async (event) => {
      if (isAdjustingEnterIndent) {
        return;
      }
      if (event.reason !== undefined) {
        return;
      }
      const document = event.document;
      if (document.languageId !== 'ctm') {
        return;
      }
      if (event.contentChanges.length !== 1) {
        return;
      }
      const change = event.contentChanges[0];
      if (!/^\r?\n[ \t]*$/.test(change.text)) {
        return;
      }

      const prevLineIndex = change.range.start.line;
      const newLineIndex = prevLineIndex + 1;
      if (newLineIndex >= document.lineCount) {
        return;
      }

      const prevLine = document.lineAt(prevLineIndex);
      if (!/^\s*\}\s*$/.test(prevLine.text)) {
        return;
      }

      const newLine = document.lineAt(newLineIndex);
      if (!/^[ \t]*$/.test(newLine.text)) {
        return;
      }

      const editor = vscode.window.activeTextEditor;
      if (!editor || editor.document.uri.toString() !== document.uri.toString()) {
        return;
      }

      const textThroughPrevLine = document.getText(
        new vscode.Range(new vscode.Position(0, 0), prevLine.range.end)
      );
      const depth = computeUnclosedBraceDepth(textThroughPrevLine);
      const tabSize =
        typeof editor.options.tabSize === 'number' ? editor.options.tabSize : 2;
      const insertSpaces =
        typeof editor.options.insertSpaces === 'boolean'
          ? editor.options.insertSpaces
          : true;
      const targetIndent = insertSpaces ? ' '.repeat(depth * tabSize) : '\t'.repeat(depth);

      if (newLine.text === targetIndent) {
        return;
      }

      isAdjustingEnterIndent = true;
      try {
        await editor.edit(
          (editBuilder) => {
            editBuilder.replace(newLine.range, targetIndent);
          },
          { undoStopBefore: false, undoStopAfter: false }
        );
      } finally {
        isAdjustingEnterIndent = false;
      }
    })
  );
}

export async function activate(context: vscode.ExtensionContext): Promise<CastamExtensionApi> {
  outputChannel = vscode.window.createOutputChannel('Castam', { log: true });
  context.subscriptions.push(outputChannel);

  registerBraceAwareEnterIndent(context);

  context.subscriptions.push(
    vscode.commands.registerCommand('castam.restartServer', async () => {
      outputChannel?.appendLine('Restarting Castam language server...');
      await startClient();
    })
  );

  context.subscriptions.push(
    vscode.workspace.onDidOpenTextDocument((document) => {
      if (document.languageId === 'ctm') {
        void ensureClientStarted();
      }
    })
  );

  context.subscriptions.push(
    vscode.workspace.onDidChangeConfiguration(async (event) => {
      if (
        event.affectsConfiguration('castam.server.path') &&
        (client !== undefined || hasCtmDocument())
      ) {
        await startClient();
      }
    })
  );

  if (hasCtmDocument()) {
    void ensureClientStarted();
  }

  return { extendMarkdownIt };
}

export async function deactivate(): Promise<void> {
  await stopClient();
  outputChannel?.dispose();
  outputChannel = undefined;
}
