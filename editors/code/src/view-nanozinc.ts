import {
	Disposable,
	Event,
	EventEmitter,
	ProviderResult,
	TextDocumentContentProvider,
	TextDocument,
	Uri,
	ViewColumn,
	window,
	workspace,
} from "vscode"
import {
	CancellationToken,
	RequestType,
	TextDocumentPositionParams,
} from "vscode-languageclient"
import { LanguageClient } from "vscode-languageclient/node"
import { isMiniZinc } from "./utils"

interface ViewNanoZincParams extends TextDocumentPositionParams {
	dataUri?: string
}

const viewNanoZincRequest = new RequestType<
	ViewNanoZincParams,
	string,
	void
>("shackle-ls/viewNanoZinc")

class NanoZincProvider implements TextDocumentContentProvider {
	readonly eventEmitter = new EventEmitter<Uri>()
	readonly uri: Uri = Uri.parse("shackle-ls-nanozinc://viewNanoZinc/nanozinc.mzn")

	private client: LanguageClient
	private subscriptions: Disposable[] = []
	private model: TextDocument | undefined
	private dataUri: Uri | undefined

	constructor(client: LanguageClient, onFinish: () => void) {
		this.client = client

		this.subscriptions.push(
			workspace.registerTextDocumentContentProvider("shackle-ls-nanozinc", this)
		)

		workspace.onDidChangeTextDocument(
			(e) => {
				if (e.document === this.model) {
					this.invalidate()
				}
			},
			this,
			this.subscriptions
		)

		workspace.onDidSaveTextDocument(
			(document) => {
				if (document.uri.toString() === this.dataUri?.toString()) {
					this.invalidate()
				}
			},
			this,
			this.subscriptions
		)

		workspace.onDidCloseTextDocument(
			(e) => {
				if (e.uri.toString() == this.uri.toString()) {
					for (const disposable of this.subscriptions) {
						disposable.dispose()
					}
					onFinish()
				}
			},
			this,
			this.subscriptions
		)
	}

	private invalidate() {
		this.eventEmitter.fire(this.uri)
	}

	async activate(model: TextDocument, dataUri: Uri | undefined) {
		this.model = model
		this.dataUri = dataUri
		const document = await workspace.openTextDocument(this.uri)
		this.eventEmitter.fire(this.uri)
		await window.showTextDocument(document, {
			viewColumn: ViewColumn.Two,
			preserveFocus: true,
		})
	}

	provideTextDocumentContent(
		_uri: Uri,
		ct: CancellationToken
	): ProviderResult<string> {
		if (!this.model) {
			return ""
		}
		const params = {
			textDocument: this.client.code2ProtocolConverter.asTextDocumentIdentifier(
				this.model
			),
			position: { line: 0, character: 0 },
			dataUri: this.dataUri?.toString(),
		}
		return this.client.sendRequest(viewNanoZincRequest, params, ct)
	}

	get onDidChange(): Event<Uri> {
		return this.eventEmitter.event
	}
}

let provider: NanoZincProvider | null = null
export async function handleNanoZincViewCommand(client: LanguageClient) {
	const editor = window.activeTextEditor
	if (!isMiniZinc(editor)) {
		return
	}
	const choice = await window.showQuickPick(
		[
			{ label: "No data file", value: "none" },
			{ label: "Select a data file…", value: "select" },
		],
		{ placeHolder: "Choose data for NanoZinc generation" }
	)
	if (!choice) {
		return
	}
	let dataUri: Uri | undefined
	if (choice.value === "select") {
		const files = await window.showOpenDialog({
			canSelectMany: false,
			openLabel: "Use data file",
			filters: { "MiniZinc data": ["dzn", "json"] },
		})
		if (!files?.length) {
			return
		}
		dataUri = files[0]
		if (dataUri.scheme !== "file") {
			void window.showErrorMessage("The data file must be a saved local file.")
			return
		}
	}
	if (!provider) {
		provider = new NanoZincProvider(client, () => {
			provider = null
		})
	}
	await provider.activate(editor.document, dataUri)
}
