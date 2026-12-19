// key-vault.js — Encrypts BYOK / OIDC session credentials in browser storage using
// Web Crypto AES-256-GCM with a non-extractable CryptoKey persisted in IndexedDB.
//
// Targets only the 3 sensitive keys used by runtime/byok.js without modifying runtime/:
// - localStorage["nsweb-byok-profiles-v1"] -> encrypted in localStorage["ak-byok-enc-v1"]
// - sessionStorage["nsweb-byok-tab-key"], ["nsweb-byok-key"] -> encrypted in sessionStorage["ak-byok-tab-enc-v1"]
//
// Legacy plaintext entries and the loopback cookie "nsweb_byok_profiles_v1" are migrated
// and removed immediately on install.

export class EncryptedKeyVault {
  static DB_NAME = "ak-key-vault";
  static STORE_NAME = "keys";
  static KEY_ID = "byok-aes-gcm";

  static LOCAL_PLAIN = "nsweb-byok-profiles-v1";
  static LOCAL_ENC = "ak-byok-enc-v1";
  static COOKIE_NAME = "nsweb_byok_profiles_v1";

  static SESSION_PLAIN = ["nsweb-byok-tab-key", "nsweb-byok-key"];
  static SESSION_ENC = "ak-byok-tab-enc-v1";

  static _installed = false;
  static _cryptoKey = null;
  static _win = null;
  static _origGet = null;
  static _origSet = null;
  static _origRemove = null;
  static _localMem = new Map();
  static _sessionMem = new Map();
  static _writeQueue = Promise.resolve();

  /**
   * Install the encrypted storage shim once, migrate any legacy plaintext entries,
   * and decrypt existing encrypted blobs into closure-private memory maps.
   */
  static async install(win = globalThis) {
    if (EncryptedKeyVault._installed) return true;
    if (!win?.crypto?.subtle || !win?.indexedDB || !win?.Storage?.prototype) {
      return false;
    }

    EncryptedKeyVault._win = win;
    EncryptedKeyVault._origGet = win.Storage.prototype.getItem;
    EncryptedKeyVault._origSet = win.Storage.prototype.setItem;
    EncryptedKeyVault._origRemove = win.Storage.prototype.removeItem;

    try {
      EncryptedKeyVault._cryptoKey = await EncryptedKeyVault._loadOrCreateKey(win.indexedDB, win.crypto.subtle);
    } catch (err) {
      console.warn("[key-vault] IndexedDB/WebCrypto unavailable; skipping vault install", err);
      return false;
    }

    // 1. Decrypt existing encrypted localStorage blob
    const rawLocalEnc = EncryptedKeyVault._rawGet(win.localStorage, EncryptedKeyVault.LOCAL_ENC);
    if (rawLocalEnc) {
      try {
        const plain = await EncryptedKeyVault._decrypt(rawLocalEnc);
        if (typeof plain === "string") {
          EncryptedKeyVault._localMem.set(EncryptedKeyVault.LOCAL_PLAIN, plain);
        }
      } catch {
        // Corrupted or key rotated; clear unreadable blob.
        EncryptedKeyVault._rawRemove(win.localStorage, EncryptedKeyVault.LOCAL_ENC);
      }
    }

    // 2. Migrate any legacy plaintext localStorage entry
    const legacyLocal = EncryptedKeyVault._rawGet(win.localStorage, EncryptedKeyVault.LOCAL_PLAIN);
    if (legacyLocal !== null) {
      if (!EncryptedKeyVault._localMem.has(EncryptedKeyVault.LOCAL_PLAIN)) {
        EncryptedKeyVault._localMem.set(EncryptedKeyVault.LOCAL_PLAIN, legacyLocal);
      }
      EncryptedKeyVault._rawRemove(win.localStorage, EncryptedKeyVault.LOCAL_PLAIN);
      EncryptedKeyVault._queuePersistLocal();
    }

    // 3. Migrate & expire any plaintext loopback cookie
    EncryptedKeyVault._expirePlainCookie(win);

    // 4. Decrypt existing encrypted sessionStorage map
    const rawSessionEnc = EncryptedKeyVault._rawGet(win.sessionStorage, EncryptedKeyVault.SESSION_ENC);
    if (rawSessionEnc) {
      try {
        const parsed = JSON.parse(await EncryptedKeyVault._decrypt(rawSessionEnc));
        if (parsed && typeof parsed === "object") {
          for (const k of EncryptedKeyVault.SESSION_PLAIN) {
            if (typeof parsed[k] === "string") {
              EncryptedKeyVault._sessionMem.set(k, parsed[k]);
            }
          }
        }
      } catch {
        EncryptedKeyVault._rawRemove(win.sessionStorage, EncryptedKeyVault.SESSION_ENC);
      }
    }

    // 5. Migrate any legacy plaintext sessionStorage entries
    let migratedSession = false;
    for (const k of EncryptedKeyVault.SESSION_PLAIN) {
      const legacyVal = EncryptedKeyVault._rawGet(win.sessionStorage, k);
      if (legacyVal !== null) {
        if (!EncryptedKeyVault._sessionMem.has(k)) {
          EncryptedKeyVault._sessionMem.set(k, legacyVal);
        }
        EncryptedKeyVault._rawRemove(win.sessionStorage, k);
        migratedSession = true;
      }
    }
    if (migratedSession) {
      EncryptedKeyVault._queuePersistSession();
    }

    // 6. Wrap Storage.prototype methods for the 3 targeted keys only
    const origGet = EncryptedKeyVault._origGet;
    const origSet = EncryptedKeyVault._origSet;
    const origRemove = EncryptedKeyVault._origRemove;

    win.Storage.prototype.getItem = function (key) {
      const k = String(key);
      if (this === win.localStorage && k === EncryptedKeyVault.LOCAL_PLAIN) {
        return EncryptedKeyVault._localMem.has(k) ? EncryptedKeyVault._localMem.get(k) : null;
      }
      if (this === win.sessionStorage && EncryptedKeyVault.SESSION_PLAIN.includes(k)) {
        return EncryptedKeyVault._sessionMem.has(k) ? EncryptedKeyVault._sessionMem.get(k) : null;
      }
      return origGet.call(this, key);
    };

    win.Storage.prototype.setItem = function (key, value) {
      const k = String(key);
      const v = String(value);
      if (this === win.localStorage && k === EncryptedKeyVault.LOCAL_PLAIN) {
        EncryptedKeyVault._localMem.set(k, v);
        // Never persist plaintext
        origRemove.call(this, EncryptedKeyVault.LOCAL_PLAIN);
        EncryptedKeyVault._expirePlainCookie(win);
        EncryptedKeyVault._queuePersistLocal();
        return;
      }
      if (this === win.sessionStorage && EncryptedKeyVault.SESSION_PLAIN.includes(k)) {
        EncryptedKeyVault._sessionMem.set(k, v);
        origRemove.call(this, k);
        EncryptedKeyVault._queuePersistSession();
        return;
      }
      return origSet.call(this, key, value);
    };

    win.Storage.prototype.removeItem = function (key) {
      const k = String(key);
      if (this === win.localStorage && k === EncryptedKeyVault.LOCAL_PLAIN) {
        EncryptedKeyVault._localMem.delete(k);
        origRemove.call(this, EncryptedKeyVault.LOCAL_PLAIN);
        origRemove.call(this, EncryptedKeyVault.LOCAL_ENC);
        EncryptedKeyVault._expirePlainCookie(win);
        return;
      }
      if (this === win.sessionStorage && EncryptedKeyVault.SESSION_PLAIN.includes(k)) {
        EncryptedKeyVault._sessionMem.delete(k);
        origRemove.call(this, k);
        EncryptedKeyVault._queuePersistSession();
        return;
      }
      return origRemove.call(this, key);
    };

    EncryptedKeyVault._installed = true;
    await EncryptedKeyVault.flush();
    return true;
  }

  /**
   * Await all queued asynchronous encryption writes.
   */
  static flush() {
    return EncryptedKeyVault._writeQueue;
  }

  /**
   * Clear all encrypted and legacy BYOK / OIDC session credentials from memory,
   * localStorage, sessionStorage, and loopback cookie.
   */
  static clear(win = EncryptedKeyVault._win || globalThis) {
    EncryptedKeyVault._localMem.clear();
    EncryptedKeyVault._sessionMem.clear();
    const rawRemove = EncryptedKeyVault._origRemove || win?.Storage?.prototype?.removeItem;
    const remove = (storage, key) => {
      try {
        if (rawRemove) rawRemove.call(storage, key);
        else storage?.removeItem?.(key);
      } catch {}
    };
    if (win?.localStorage) {
      remove(win.localStorage, EncryptedKeyVault.LOCAL_PLAIN);
      remove(win.localStorage, EncryptedKeyVault.LOCAL_ENC);
    }
    if (win?.sessionStorage) {
      for (const k of EncryptedKeyVault.SESSION_PLAIN) {
        remove(win.sessionStorage, k);
      }
      remove(win.sessionStorage, EncryptedKeyVault.SESSION_ENC);
      remove(win.sessionStorage, "nsweb-byok-router");
      remove(win.sessionStorage, "nsweb-byok-model");
    }
    EncryptedKeyVault._expirePlainCookie(win);
    EncryptedKeyVault._writeQueue = Promise.resolve();
  }

  /**
   * Attach a capture-phase click listener on #ns-apply so async encryption completes
   * before location.reload() runs.
   */
  static guardApply(root, byok, models) {
    const applyBtn = root?.querySelector?.("#ns-apply");
    if (!applyBtn || applyBtn.dataset?.pwVaultGuarded === "1") return;
    if (applyBtn.dataset) applyBtn.dataset.pwVaultGuarded = "1";

    applyBtn.addEventListener("click", async (event) => {
      if (!EncryptedKeyVault._installed) return;
      event.preventDefault();
      event.stopImmediatePropagation();

      const keyEl = root.querySelector("#ns-key");
      const routerEl = root.querySelector("#ns-router");
      const modelEl = root.querySelector("#ns-model");
      const key = String(keyEl?.value || "").trim();
      if (!key) return;

      const rawModel = String(modelEl?.value || "").trim();
      const model = models?.normalizeModelName ? models.normalizeModelName(rawModel) : rawModel;
      const router = String(routerEl?.value || "").trim();
      const existing = byok.getSelectedByokProfile?.();
      const draft = {
        ...(existing ? { id: existing.id } : {}),
        name: existing?.name || byok.guessByokProfileName?.({ router, model }) || "LLM setup",
        key,
        router,
        model,
      };

      const saved = byok.upsertByokProfile(draft, { select: true }).profile;
      byok.saveTabByokSetup(saved);
      EncryptedKeyVault._expirePlainCookie(EncryptedKeyVault._win || globalThis);
      await EncryptedKeyVault.flush();

      try {
        const p = new URLSearchParams(location.search);
        if (p.has("key")) {
          p.delete("key");
          const qs = p.toString();
          history.replaceState(null, "", location.pathname + (qs ? "?" + qs : "") + location.hash);
        }
      } catch {}
      location.reload();
    }, true);
  }

  static _rawGet(storage, key) {
    try { return EncryptedKeyVault._origGet.call(storage, key); } catch { return null; }
  }

  static _rawSet(storage, key, val) {
    try { EncryptedKeyVault._origSet.call(storage, key, val); } catch {}
  }

  static _rawRemove(storage, key) {
    try { EncryptedKeyVault._origRemove.call(storage, key); } catch {}
  }

  static _expirePlainCookie(win) {
    try {
      if (!win?.document) return;
      const prefix = `${EncryptedKeyVault.COOKIE_NAME}=`;
      if (win.document.cookie.split("; ").some((c) => c.startsWith(prefix))) {
        win.document.cookie = `${EncryptedKeyVault.COOKIE_NAME}=; Path=/; Max-Age=0; SameSite=Lax`;
      }
    } catch {}
  }

  static _queuePersistLocal() {
    const win = EncryptedKeyVault._win;
    if (!win) return;
    const hasVal = EncryptedKeyVault._localMem.has(EncryptedKeyVault.LOCAL_PLAIN);
    const val = hasVal ? EncryptedKeyVault._localMem.get(EncryptedKeyVault.LOCAL_PLAIN) : null;
    EncryptedKeyVault._writeQueue = EncryptedKeyVault._writeQueue.then(async () => {
      if (!hasVal || val === null) {
        EncryptedKeyVault._rawRemove(win.localStorage, EncryptedKeyVault.LOCAL_ENC);
        return;
      }
      const enc = await EncryptedKeyVault._encrypt(val);
      EncryptedKeyVault._rawSet(win.localStorage, EncryptedKeyVault.LOCAL_ENC, enc);
    }).catch(() => {});
  }

  static _queuePersistSession() {
    const win = EncryptedKeyVault._win;
    if (!win) return;
    const snapshot = {};
    let count = 0;
    for (const k of EncryptedKeyVault.SESSION_PLAIN) {
      if (EncryptedKeyVault._sessionMem.has(k)) {
        snapshot[k] = EncryptedKeyVault._sessionMem.get(k);
        count++;
      }
    }
    EncryptedKeyVault._writeQueue = EncryptedKeyVault._writeQueue.then(async () => {
      if (!count) {
        EncryptedKeyVault._rawRemove(win.sessionStorage, EncryptedKeyVault.SESSION_ENC);
        return;
      }
      const enc = await EncryptedKeyVault._encrypt(JSON.stringify(snapshot));
      EncryptedKeyVault._rawSet(win.sessionStorage, EncryptedKeyVault.SESSION_ENC, enc);
    }).catch(() => {});
  }

  static async _encrypt(plaintext) {
    const subtle = EncryptedKeyVault._win.crypto.subtle;
    const iv = EncryptedKeyVault._win.crypto.getRandomValues(new Uint8Array(12));
    const encoded = new TextEncoder().encode(plaintext);
    const cipherBuf = await subtle.encrypt({ name: "AES-GCM", iv }, EncryptedKeyVault._cryptoKey, encoded);
    return JSON.stringify({
      v: 1,
      iv: EncryptedKeyVault._bytesToBase64(iv),
      ct: EncryptedKeyVault._bytesToBase64(new Uint8Array(cipherBuf)),
    });
  }

  static async _decrypt(rawJson) {
    const parsed = JSON.parse(rawJson);
    if (!parsed || parsed.v !== 1 || !parsed.iv || !parsed.ct) {
      throw new Error("Invalid vault payload");
    }
    const subtle = EncryptedKeyVault._win.crypto.subtle;
    const iv = EncryptedKeyVault._base64ToBytes(parsed.iv);
    const ct = EncryptedKeyVault._base64ToBytes(parsed.ct);
    const plainBuf = await subtle.decrypt({ name: "AES-GCM", iv }, EncryptedKeyVault._cryptoKey, ct);
    return new TextDecoder().decode(plainBuf);
  }

  static _bytesToBase64(bytes) {
    let bin = "";
    for (let i = 0; i < bytes.length; i++) bin += String.fromCharCode(bytes[i]);
    return btoa(bin);
  }

  static _base64ToBytes(b64) {
    const bin = atob(b64);
    const out = new Uint8Array(bin.length);
    for (let i = 0; i < bin.length; i++) out[i] = bin.charCodeAt(i);
    return out;
  }

  static _loadOrCreateKey(idb, subtle) {
    return new Promise((resolve, reject) => {
      const req = idb.open(EncryptedKeyVault.DB_NAME, 1);
      req.onupgradeneeded = () => {
        const db = req.result;
        if (!db.objectStoreNames.contains(EncryptedKeyVault.STORE_NAME)) {
          db.createObjectStore(EncryptedKeyVault.STORE_NAME);
        }
      };
      req.onerror = () => reject(req.error || new Error("IndexedDB open failed"));
      req.onsuccess = () => {
        const db = req.result;
        const tx = db.transaction(EncryptedKeyVault.STORE_NAME, "readonly");
        const getReq = tx.objectStore(EncryptedKeyVault.STORE_NAME).get(EncryptedKeyVault.KEY_ID);
        getReq.onerror = () => {
          db.close();
          reject(getReq.error || new Error("IndexedDB get failed"));
        };
        getReq.onsuccess = async () => {
          if (getReq.result) {
            db.close();
            resolve(getReq.result);
            return;
          }
          try {
            const key = await subtle.generateKey({ name: "AES-GCM", length: 256 }, false, ["encrypt", "decrypt"]);
            const wtx = db.transaction(EncryptedKeyVault.STORE_NAME, "readwrite");
            wtx.objectStore(EncryptedKeyVault.STORE_NAME).put(key, EncryptedKeyVault.KEY_ID);
            wtx.oncomplete = () => {
              db.close();
              resolve(key);
            };
            wtx.onerror = () => {
              db.close();
              reject(wtx.error || new Error("IndexedDB put failed"));
            };
          } catch (err) {
            db.close();
            reject(err);
          }
        };
      };
    });
  }
}
