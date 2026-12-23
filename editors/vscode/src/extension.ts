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

export async function activate(context: vscode.ExtensionContext): Promise<CastamExtensionApi> {
  outputChannel = vscode.window.createOutputChannel('Castam', { log: true });
  context.subscriptions.push(outputChannel);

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
