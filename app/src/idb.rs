use wasm_bindgen::{JsCast, JsValue};
use web_sys::{Event, IdbDatabase, IdbFactory, IdbOpenDbRequest, IdbRequest, IdbTransactionMode};

pub(crate) const IDB_NAME: &str = "heddobureika";
pub(crate) const IDB_VERSION: u32 = 3;

pub(crate) const IDB_STORE_BOOT: &str = "boot";
pub(crate) const IDB_STORE_SETTINGS: &str = "settings";
pub(crate) const IDB_STORE_SNAPSHOT: &str = "snapshot";
pub(crate) const IDB_STORE_IDENTITY: &str = "identity";
pub(crate) const IDB_STORE_PRIVATE_IMAGES: &str = "private_images";
pub(crate) const IDB_STORE_PRIVATE_IMAGE_REFS: &str = "private_image_refs";

const ALL_STORES: &[&str] = &[
    IDB_STORE_BOOT,
    IDB_STORE_SETTINGS,
    IDB_STORE_SNAPSHOT,
    IDB_STORE_IDENTITY,
    IDB_STORE_PRIVATE_IMAGES,
    IDB_STORE_PRIVATE_IMAGE_REFS,
];

/// A connection for one piece of work, closed when dropped. An open
/// connection is never released on its own, so opening one per save without
/// closing it accumulates connections for the whole session (and would block
/// a future schema upgrade from another tab). Closing is safe right after
/// issuing requests: the browser lets pending transactions finish first.
pub(crate) struct ScopedDb(IdbDatabase);

impl std::ops::Deref for ScopedDb {
    type Target = IdbDatabase;

    fn deref(&self) -> &IdbDatabase {
        &self.0
    }
}

impl Drop for ScopedDb {
    fn drop(&mut self) {
        self.0.close();
    }
}

pub(crate) async fn open_scoped_db() -> Result<ScopedDb, JsValue> {
    open_db().await.map(ScopedDb)
}

/// Opens a connection the caller owns and must `close()`. Prefer
/// [`open_scoped_db`] unless the connection is deliberately kept around.
pub(crate) async fn open_db() -> Result<IdbDatabase, JsValue> {
    let factory = idb_factory()?;
    let request = factory.open_with_u32(IDB_NAME, IDB_VERSION)?;
    attach_upgrade_handler(&request);
    let db_value = wasm_bindgen_futures::JsFuture::from(request_to_promise(request.into())).await?;
    db_value.dyn_into::<IdbDatabase>()
}

pub(crate) async fn idb_get_bytes(
    db: &IdbDatabase,
    store: &str,
    key: &str,
) -> Result<Option<Vec<u8>>, JsValue> {
    let tx = db.transaction_with_str_and_mode(store, IdbTransactionMode::Readonly)?;
    let store = tx.object_store(store)?;
    let request = store.get(&JsValue::from_str(key))?;
    let value = wasm_bindgen_futures::JsFuture::from(request_to_promise(request)).await?;
    if value.is_undefined() || value.is_null() {
        return Ok(None);
    }
    let array = js_sys::Uint8Array::new(&value);
    Ok(Some(array.to_vec()))
}

pub(crate) async fn idb_put_bytes(
    db: &IdbDatabase,
    store: &str,
    key: &str,
    value: &[u8],
) -> Result<(), JsValue> {
    let tx = db.transaction_with_str_and_mode(store, IdbTransactionMode::Readwrite)?;
    let store = tx.object_store(store)?;
    let array = js_sys::Uint8Array::from(value);
    let request = store.put_with_key(&array.buffer(), &JsValue::from_str(key))?;
    let _ = wasm_bindgen_futures::JsFuture::from(request_to_promise(request)).await?;
    Ok(())
}

pub(crate) async fn idb_get_string(
    db: &IdbDatabase,
    store: &str,
    key: &str,
) -> Result<Option<String>, JsValue> {
    let tx = db.transaction_with_str_and_mode(store, IdbTransactionMode::Readonly)?;
    let store = tx.object_store(store)?;
    let request = store.get(&JsValue::from_str(key))?;
    let value = wasm_bindgen_futures::JsFuture::from(request_to_promise(request)).await?;
    if value.is_undefined() || value.is_null() {
        return Ok(None);
    }
    let raw = value.as_string().unwrap_or_default();
    if raw.trim().is_empty() {
        return Ok(None);
    }
    Ok(Some(raw))
}

/// A save is durable only when its transaction completes, not when the put
/// request succeeds (the transaction can still abort after that request).
pub(crate) async fn idb_put_bytes_committed(
    db: &IdbDatabase,
    store: &str,
    key: &str,
    value: &[u8],
) -> Result<(), JsValue> {
    let tx = db.transaction_with_str_and_mode(store, IdbTransactionMode::Readwrite)?;
    let completion = js_sys::Promise::new(&mut |resolve, reject| {
        tx.set_oncomplete(Some(&resolve));
        tx.set_onabort(Some(&reject));
        tx.set_onerror(Some(&reject));
    });
    let result = async {
        let array = js_sys::Uint8Array::from(value);
        tx.object_store(store)?
            .put_with_key(&array.buffer(), &JsValue::from_str(key))?;
        wasm_bindgen_futures::JsFuture::from(completion)
            .await
            .map_err(|_| JsValue::from_str("IndexedDB transaction did not commit"))?;
        Ok(())
    }
    .await;
    tx.set_oncomplete(None);
    tx.set_onabort(None);
    tx.set_onerror(None);
    result
}

pub(crate) async fn idb_put_string(
    db: &IdbDatabase,
    store: &str,
    key: &str,
    value: &str,
) -> Result<(), JsValue> {
    let tx = db.transaction_with_str_and_mode(store, IdbTransactionMode::Readwrite)?;
    let store = tx.object_store(store)?;
    let request = store.put_with_key(&JsValue::from_str(value), &JsValue::from_str(key))?;
    let _ = wasm_bindgen_futures::JsFuture::from(request_to_promise(request)).await?;
    Ok(())
}

pub(crate) async fn idb_delete_key(
    db: &IdbDatabase,
    store: &str,
    key: &str,
) -> Result<(), JsValue> {
    let tx = db.transaction_with_str_and_mode(store, IdbTransactionMode::Readwrite)?;
    let store = tx.object_store(store)?;
    let request = store.delete(&JsValue::from_str(key))?;
    let _ = wasm_bindgen_futures::JsFuture::from(request_to_promise(request)).await?;
    Ok(())
}

pub(crate) fn js_err(error: JsValue) -> String {
    if let Some(value) = error.as_string() {
        return value;
    }
    if let Ok(message) = js_sys::Reflect::get(&error, &JsValue::from_str("message")) {
        if let Some(message) = message.as_string() {
            return message;
        }
    }
    if let Ok(json) = js_sys::JSON::stringify(&error) {
        if let Some(value) = json.as_string() {
            return value;
        }
    }
    "js error".to_string()
}

fn idb_factory() -> Result<IdbFactory, JsValue> {
    let window = web_sys::window().ok_or_else(|| JsValue::from_str("missing window"))?;
    window
        .indexed_db()?
        .ok_or_else(|| JsValue::from_str("indexeddb unavailable"))
}

/// The request an IndexedDB event was fired at. Handlers read it from the
/// event instead of capturing a clone: a handler that never fires would
/// otherwise keep its own request (and that request's result) alive forever.
fn event_request(event: &Event) -> Option<IdbRequest> {
    event.target()?.dyn_into::<IdbRequest>().ok()
}

fn attach_upgrade_handler(request: &IdbOpenDbRequest) {
    // `once_into_js` hands the closure to the JS garbage collector, so one
    // that is never called (no upgrade needed) is reclaimed with its request.
    let on_upgrade = wasm_bindgen::closure::Closure::once_into_js(move |event: Event| {
        let Some(result) = event_request(&event).and_then(|request| request.result().ok()) else {
            return;
        };
        let Ok(db) = result.dyn_into::<IdbDatabase>() else {
            return;
        };
        reset_stores(&db);
    });
    request.set_onupgradeneeded(Some(on_upgrade.unchecked_ref()));
}

fn reset_stores(db: &IdbDatabase) {
    for store in ALL_STORES {
        let _ = db.delete_object_store(store);
    }
    for store in ALL_STORES {
        let _ = db.create_object_store(store);
    }
}

fn request_to_promise(request: IdbRequest) -> js_sys::Promise {
    js_sys::Promise::new(&mut |resolve, reject| {
        // Only one of the two ever fires. See `attach_upgrade_handler` for
        // why they are JS-owned and do not capture the request.
        let on_success = wasm_bindgen::closure::Closure::once_into_js(move |event: Event| {
            let result = event_request(&event)
                .and_then(|request| request.result().ok())
                .unwrap_or(JsValue::UNDEFINED);
            let _ = resolve.call1(&JsValue::NULL, &result);
        });
        let on_error = wasm_bindgen::closure::Closure::once_into_js(move |_event: Event| {
            let _ = reject.call1(
                &JsValue::NULL,
                &JsValue::from_str("indexeddb request failed"),
            );
        });
        request.set_onsuccess(Some(on_success.unchecked_ref()));
        request.set_onerror(Some(on_error.unchecked_ref()));
    })
}
