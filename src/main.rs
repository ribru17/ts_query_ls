use clap::{Parser, Subcommand};
use cli::{
    check::check_paths,
    format::{format_paths, format_stdin},
    lint::lint_paths,
    profile::profile_paths,
};
use core::fmt;
use futures::stream::{BoxStream, StreamExt, once};
use std::{
    collections::{BTreeSet, HashMap, HashSet},
    env,
    fs::{self},
    path::{Path, PathBuf},
    str,
    sync::{
        Arc, LazyLock, RwLock,
        atomic::{AtomicBool, Ordering},
    },
};
use tracing_subscriber::{layer::SubscriberExt, util::SubscriberInitExt};
use ts_query_ls::{FormattingOptions, Options};

use dashmap::DashMap;
use ropey::Rope;
use tower_lsp::{
    Client, ClientSocket, LanguageServer, Loopback, LspService, Server,
    jsonrpc::{Request, Result},
    lsp_types::{
        ClientCapabilities, CodeActionKind, CodeActionOptions, CodeActionParams,
        CodeActionProviderCapability, CodeActionResponse, CompletionOptions, CompletionParams,
        CompletionResponse, DiagnosticOptions, DiagnosticServerCapabilities,
        DidChangeConfigurationParams, DidChangeTextDocumentParams, DidCloseTextDocumentParams,
        DidOpenTextDocumentParams, DidSaveTextDocumentParams, DocumentDiagnosticParams,
        DocumentDiagnosticReportResult, DocumentFormattingParams, DocumentHighlight,
        DocumentHighlightParams, DocumentRangeFormattingParams, DocumentSymbolParams,
        DocumentSymbolResponse, GotoDefinitionParams, GotoDefinitionResponse, Hover, HoverParams,
        HoverProviderCapability, InitializeParams, InitializeResult, Location, OneOf,
        ReferenceParams, RenameParams, SelectionRange, SelectionRangeParams,
        SelectionRangeProviderCapability, SemanticTokenModifier, SemanticTokenType,
        SemanticTokensFullOptions, SemanticTokensLegend, SemanticTokensOptions,
        SemanticTokensParams, SemanticTokensRangeParams, SemanticTokensRangeResult,
        SemanticTokensResult, SemanticTokensServerCapabilities, ServerCapabilities,
        SymbolInformation, TextDocumentSyncCapability, TextDocumentSyncKind, TextEdit, Url,
        WorkDoneProgressOptions, WorkspaceEdit, WorkspaceSymbolOptions, WorkspaceSymbolParams,
    },
};
use tree_sitter::{Language, Tree, wasmtime::Engine};

use handlers::{
    code_action, completion, diagnostic, did_change, did_change_configuration, did_close, did_open,
    did_save, document_highlight, document_symbol, formatting, goto_definition, hover, initialize,
    references, rename, selection_range, semantic_tokens, shutdown, workspace_symbol,
};
use logging::LspLogLayer;

mod cli;
mod handlers;
mod logging;
mod test_helpers;
mod util;

static SERVER_CAPABILITIES: LazyLock<ServerCapabilities> = LazyLock::new(|| ServerCapabilities {
    text_document_sync: Some(TextDocumentSyncCapability::Kind(
        TextDocumentSyncKind::INCREMENTAL,
    )),
    diagnostic_provider: Some(DiagnosticServerCapabilities::Options(DiagnosticOptions {
        identifier: Some(String::from("ts_query_ls")),
        inter_file_dependencies: true,
        ..Default::default()
    })),
    code_action_provider: Some(CodeActionProviderCapability::Options(CodeActionOptions {
        code_action_kinds: Some(vec![CodeActionKind::QUICKFIX]),
        ..Default::default()
    })),
    references_provider: Some(OneOf::Left(true)),
    rename_provider: Some(OneOf::Left(true)),
    definition_provider: Some(OneOf::Left(true)),
    document_formatting_provider: Some(OneOf::Left(true)),
    document_range_formatting_provider: Some(OneOf::Left(true)),
    completion_provider: Some(CompletionOptions {
        trigger_characters: Some(
            ["@", "\"", "\\", "(", "/", ".", "#", "!"]
                .map(ToOwned::to_owned)
                .into(),
        ),
        ..CompletionOptions::default()
    }),
    document_highlight_provider: Some(OneOf::Left(true)),
    semantic_tokens_provider: Some(SemanticTokensServerCapabilities::SemanticTokensOptions(
        SemanticTokensOptions {
            legend: SemanticTokensLegend {
                token_types: vec![
                    SemanticTokenType::INTERFACE,
                    SemanticTokenType::VARIABLE,
                    SemanticTokenType::NAMESPACE,
                    SemanticTokenType::KEYWORD,
                ],
                token_modifiers: vec![SemanticTokenModifier::DEFAULT_LIBRARY],
            },
            full: Some(SemanticTokensFullOptions::Bool(true)),
            range: Some(true),
            ..Default::default()
        },
    )),
    hover_provider: Some(HoverProviderCapability::Simple(true)),
    document_symbol_provider: Some(OneOf::Left(true)),
    selection_range_provider: Some(SelectionRangeProviderCapability::Simple(true)),
    workspace_symbol_provider: Some(OneOf::Right(WorkspaceSymbolOptions {
        work_done_progress_options: WorkDoneProgressOptions {
            work_done_progress: Some(true),
        },
        resolve_provider: None,
    })),
    ..Default::default()
});
static ENGINE: LazyLock<Engine> = LazyLock::new(Engine::default);
static QUERY_LANGUAGE: LazyLock<Language> = LazyLock::new(|| tree_sitter_tsquery::LANGUAGE.into());
#[cfg(test)]
static RUST_LANGUAGE: LazyLock<Language> = LazyLock::new(|| tree_sitter_rust::LANGUAGE.into());

#[derive(PartialEq, Eq, Hash, Clone, PartialOrd, Ord, Debug)]
struct SymbolInfo {
    label: String,
    named: bool,
}

impl fmt::Display for SymbolInfo {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let delims = if self.named { ('(', ')') } else { ('"', '"') };
        write!(f, "{}{}{}", delims.0, self.label, delims.1)
    }
}

#[derive(Clone)]
struct ImportedUri {
    /// The start column, in bytes.
    start_col: u32,
    /// The end column, in bytes.
    end_col: u32,
    /// The name of the module.
    name: String,
    /// The URI of the associated document, if it exists.
    uri: Option<Url>,
}

impl ImportedUri {
    const fn new(start_col: u32, end_col: u32, name: String, uri: Option<Url>) -> Self {
        Self {
            start_col,
            end_col,
            name,
            uri,
        }
    }
}

#[derive(Clone)]
struct DocumentData {
    /// The document's text content.
    rope: Rope,
    /// The document's parsed CST.
    tree: Tree,
    /// Document version. `None` if the document has not been opened by the editor (i.e., it was
    /// constructed because an open document imports it).
    version: Option<i32>,
    /// The query language name for the document, if it exists.
    language_name: Option<String>,
    /// The modules imported by this document.
    imported_uris: Vec<ImportedUri>,
}

#[derive(Clone, Debug)]
struct LanguageData {
    name: String,
    symbols_set: HashSet<SymbolInfo>,
    symbols_vec: Vec<SymbolInfo>,
    fields_set: HashSet<String>,
    fields_vec: Vec<String>,
    supertype_map: HashMap<SymbolInfo, BTreeSet<SymbolInfo>>,
    language: Language,
}

trait LspClient: Send + Sync + 'static {
    fn send_request<R>(
        &self,
        params: R::Params,
    ) -> impl std::future::Future<Output = tower_lsp::jsonrpc::Result<R::Result>> + Send
    where
        R: tower_lsp::lsp_types::request::Request,
        <R as tower_lsp::lsp_types::request::Request>::Params: Send;

    fn send_notification<N>(
        &self,
        params: N::Params,
    ) -> impl std::future::Future<Output = ()> + std::marker::Send
    where
        N: tower_lsp::lsp_types::notification::Notification,
        <N as tower_lsp::lsp_types::notification::Notification>::Params: Send;
}

impl LspClient for Client {
    async fn send_request<R>(&self, params: R::Params) -> tower_lsp::jsonrpc::Result<R::Result>
    where
        R: tower_lsp::lsp_types::request::Request,
        <R as tower_lsp::lsp_types::request::Request>::Params: Send,
    {
        self.send_request::<R>(params).await
    }

    async fn send_notification<N>(&self, params: N::Params)
    where
        N: tower_lsp::lsp_types::notification::Notification,
        <N as tower_lsp::lsp_types::notification::Notification>::Params: Send,
    {
        self.send_notification::<N>(params).await;
    }
}

struct Backend<C: LspClient> {
    client: C,
    shutdown_received: Arc<AtomicBool>,
    client_capabilities: Arc<tokio::sync::RwLock<ClientCapabilities>>,
    document_map: DashMap<Url, DocumentData>,
    language_map: DashMap<String, Arc<LanguageData>>,
    /// A map from URI -> URIs that depend on that URI
    dependents: DashMap<Url, HashSet<Url>>,
    options: Arc<tokio::sync::RwLock<Options>>,
    workspace_paths: Arc<RwLock<Vec<PathBuf>>>,
}

#[tower_lsp::async_trait]
impl<C: LspClient> LanguageServer for Backend<C> {
    async fn initialize(&self, params: InitializeParams) -> Result<InitializeResult> {
        initialize::initialize(self, params).await
    }

    async fn did_change_configuration(&self, params: DidChangeConfigurationParams) {
        did_change_configuration::did_change_configuration(self, params).await;
    }

    async fn shutdown(&self) -> Result<()> {
        Ok(shutdown::shutdown(self))
    }

    async fn goto_definition(
        &self,
        params: GotoDefinitionParams,
    ) -> Result<Option<GotoDefinitionResponse>> {
        Ok(goto_definition::goto_definition(self, &params))
    }

    async fn did_open(&self, params: DidOpenTextDocumentParams) {
        did_open::did_open(self, params).await;
    }

    async fn did_close(&self, params: DidCloseTextDocumentParams) {
        did_close::did_close(self, &params);
    }

    async fn did_save(&self, params: DidSaveTextDocumentParams) {
        did_save::did_save(self, params);
    }

    async fn did_change(&self, params: DidChangeTextDocumentParams) {
        did_change::did_change(self, params).await;
    }

    async fn references(&self, params: ReferenceParams) -> Result<Option<Vec<Location>>> {
        Ok(references::references(self, &params))
    }

    async fn document_highlight(
        &self,
        params: DocumentHighlightParams,
    ) -> Result<Option<Vec<DocumentHighlight>>> {
        Ok(document_highlight::document_highlight(self, &params))
    }

    async fn rename(&self, params: RenameParams) -> Result<Option<WorkspaceEdit>> {
        rename::rename(self, &params)
    }

    async fn completion(&self, params: CompletionParams) -> Result<Option<CompletionResponse>> {
        completion::completion(self, params).await
    }

    async fn formatting(&self, params: DocumentFormattingParams) -> Result<Option<Vec<TextEdit>>> {
        Ok(formatting::formatting(self, &params).await)
    }

    async fn range_formatting(
        &self,
        params: DocumentRangeFormattingParams,
    ) -> Result<Option<Vec<TextEdit>>> {
        Ok(formatting::range_formatting(self, &params).await)
    }

    async fn semantic_tokens_full(
        &self,
        params: SemanticTokensParams,
    ) -> Result<Option<SemanticTokensResult>> {
        Ok(semantic_tokens::semantic_tokens_full(self, &params))
    }

    async fn semantic_tokens_range(
        &self,
        params: SemanticTokensRangeParams,
    ) -> Result<Option<SemanticTokensRangeResult>> {
        Ok(semantic_tokens::semantic_tokens_range(self, &params))
    }

    async fn hover(&self, params: HoverParams) -> Result<Option<Hover>> {
        hover::hover(self, params).await
    }

    async fn document_symbol(
        &self,
        params: DocumentSymbolParams,
    ) -> Result<Option<DocumentSymbolResponse>> {
        Ok(document_symbol::document_symbol(self, &params))
    }

    async fn symbol(
        &self,
        params: WorkspaceSymbolParams,
    ) -> Result<Option<Vec<SymbolInformation>>> {
        workspace_symbol::symbol(self, params).await
    }

    async fn diagnostic(
        &self,
        params: DocumentDiagnosticParams,
    ) -> Result<DocumentDiagnosticReportResult> {
        diagnostic::diagnostic(self, params).await
    }

    async fn code_action(&self, params: CodeActionParams) -> Result<Option<CodeActionResponse>> {
        Ok(code_action::code_action(self, params))
    }

    async fn selection_range(
        &self,
        params: SelectionRangeParams,
    ) -> Result<Option<Vec<SelectionRange>>> {
        Ok(selection_range::selection_range(self, &params))
    }
}

#[derive(Parser)]
#[command(
    name = "ts_query_ls",
    version = env!("CARGO_PKG_VERSION"),
    about = "LSP implementation for Tree-sitter's query files"
)]
struct Arguments {
    #[command(subcommand)]
    commands: Option<Commands>,
}

#[derive(Subcommand)]
enum Commands {
    /// Format query files.
    Format {
        /// Paths to .scm files or directories to search.
        paths: Vec<PathBuf>,

        /// Read a query from stdin and write the formatted query to stdout.
        #[arg(long, conflicts_with = "paths")]
        stdin: bool,

        /// Only check that formatting is valid, do not write.
        #[arg(long, short)]
        check: bool,

        /// String representing server's JSON configuration.
        #[arg(long)]
        config: Option<String>,
    },
    /// Check query files for errors. This command performs a superset of the work done by the lint
    /// command. It reads the query's language to validate query structure, node names, etc.
    Check {
        /// Paths to .scm files or directories to search.
        paths: Vec<PathBuf>,

        /// The workspace directory where imported query modules are searched when `; inherits` is
        /// used. Defaults to the current directory.
        #[arg(long, short)]
        workspace: Option<PathBuf>,

        /// String representing server's JSON configuration.
        #[arg(long, short)]
        config: Option<String>,

        /// Check for valid formatting.
        #[arg(long, short)]
        format: bool,

        /// Apply fixes to diagnostics that have them.
        #[arg(long)]
        fix: bool,

        /// List of languages to be ignored, e.g. `--ignore c lua ...`.
        #[arg(long, short, value_parser, num_args = 1..)]
        ignore: Vec<String>,
    },
    /// Lint the query files in the given files and/or directories for errors. This differs from
    /// `check` because it does not perform a full semantic analysis (e.g. analyzing for impossible
    /// patterns), but it does validate that there are no invalid captures or predicatesas specified
    /// by the configuration options. Useful when you don't (yet?) have access to the parser objects.
    Lint {
        /// Paths to .scm files or directories to search.
        paths: Vec<PathBuf>,

        /// The workspace directory where imported query modules are searched when `; inherits` is
        /// used. Defaults to the current directory.
        #[arg(long, short)]
        workspace: Option<PathBuf>,

        /// String representing server's JSON configuration.
        #[arg(long, short)]
        config: Option<String>,

        /// Apply fixes to diagnostics, when possible.
        #[arg(long, short)]
        fix: bool,
    },
    /// Profile each pattern in the given queries, outputting the time it takes them to compile.
    Profile {
        /// Paths to .scm files or directories to search.
        paths: Vec<PathBuf>,

        /// String representing server's JSON configuration.
        #[arg(long, short)]
        config: Option<String>,

        /// Whether to profile the entire query file, rather than each pattern within the query.
        #[arg(long, short)]
        per_file: bool,
    },
}

/// Return the given config string, or read it from a config file if not given. This function can
/// exit the program.
fn get_config_str(config: Option<String>) -> String {
    if let Some(config_str) = config {
        config_str
    } else {
        let config_file_path = Path::new(".tsqueryrc.json");
        fs::read_to_string(config_file_path).unwrap_or_else(|_| {
            eprintln!("No config parameter given, and no .tsqueryrc.json found");
            std::process::exit(1);
        })
    }
}

struct ExitOnClose {
    socket: ClientSocket,
    shutdown_received: Arc<AtomicBool>,
}

impl Loopback for ExitOnClose {
    type RequestStream = BoxStream<'static, Request>;
    type ResponseSink = <ClientSocket as Loopback>::ResponseSink;

    fn split(self) -> (Self::RequestStream, Self::ResponseSink) {
        let (requests, responses) = self.socket.split();
        let requests = requests
            .chain(once(async move {
                // tower-lsp closes this stream on exit but waits for stdin EOF.
                // Tokio's stdin read cannot be cancelled, so terminate the process.
                std::process::exit(i32::from(!self.shutdown_received.load(Ordering::Relaxed)));
            }))
            .boxed();
        (requests, responses)
    }
}

#[tokio::main]
async fn main() {
    let args = Arguments::parse();
    match args.commands {
        Some(Commands::Format {
            paths,
            stdin,
            check,
            config,
        }) => {
            let fmt_options = if let Some(config) = config {
                let Ok(options) = serde_json::from_str::<Options>(&config) else {
                    eprintln!("Could not parse the provided configuration");
                    std::process::exit(1);
                };
                options.formatting_options
            } else if let Ok(config) = fs::read_to_string(Path::new(".tsqueryrc.json")) {
                let Ok(options) = serde_json::from_str::<Options>(&config) else {
                    eprintln!("Could not parse the configuration file");
                    std::process::exit(1);
                };
                options.formatting_options
            } else {
                FormattingOptions::default()
            };
            let exit_code = if stdin {
                format_stdin(check, fmt_options)
            } else {
                format_paths(&paths, check, fmt_options).await
            };
            std::process::exit(exit_code);
        }
        Some(Commands::Check {
            paths,
            ignore,
            workspace,
            config,
            format,
            fix,
        }) => {
            let config_str = get_config_str(config);
            std::process::exit(
                check_paths(&paths, ignore, config_str, workspace, format, fix).await,
            );
        }
        Some(Commands::Lint {
            paths,
            workspace,
            config,
            fix,
        }) => {
            let config_str = get_config_str(config);
            std::process::exit(lint_paths(&paths, config_str, workspace, fix).await)
        }
        Some(Commands::Profile {
            paths,
            per_file,
            config,
        }) => {
            let config_str = get_config_str(config);
            profile_paths(&paths, config_str, per_file).await;
            std::process::exit(0);
        }
        None => {}
    }

    let stdin = tokio::io::stdin();
    let stdout = tokio::io::stdout();

    let options = Arc::new(Options::default().into());
    let shutdown_received = Arc::new(AtomicBool::new(false));
    let (service, socket) = LspService::build(|client| {
        let lsp_layer = LspLogLayer::new(client.clone());
        tracing_subscriber::registry().with(lsp_layer).init();

        Backend {
            client,
            shutdown_received: shutdown_received.clone(),
            document_map: DashMap::default(),
            language_map: DashMap::default(),
            workspace_paths: Arc::default(),
            client_capabilities: Arc::default(),
            dependents: DashMap::default(),
            options,
        }
    })
    .finish();

    let socket = ExitOnClose {
        socket,
        shutdown_received,
    };

    Server::new(stdin, stdout, socket).serve(service).await;
}
