use std::sync::atomic::Ordering;

use tracing::info;

use crate::{Backend, LspClient};

pub fn shutdown<C: LspClient>(backend: &Backend<C>) {
    backend.shutdown_received.store(true, Ordering::Relaxed);
    info!("ts_query_ls shutdown");
}
