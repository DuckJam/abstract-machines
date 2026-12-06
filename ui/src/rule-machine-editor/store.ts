import type { MachineFile } from './model';

/**
 * Where saved machines live. The page takes any implementation, so you can
 * back it with your own API, e.g.
 *
 *   const apiStore: MachineStore = {
 *     list:   async () => (await fetch('/api/machines')).json(),
 *     load:   async (n) => (await fetch(`/api/machines/${n}`)).json(),
 *     save:   async (n, f) => { await fetch(`/api/machines/${n}`, { method: 'PUT', body: JSON.stringify(f) }); },
 *     remove: async (n) => { await fetch(`/api/machines/${n}`, { method: 'DELETE' }); },
 *   };
 */
export interface MachineStore {
  list(): Promise<string[]>;
  load(name: string): Promise<MachineFile | null>;
  save(name: string, file: MachineFile): Promise<void>;
  remove(name: string): Promise<void>;
}

const PREFIX = 'abstract-machine-rules:';
export const MACHINE_LIBRARY_EVENT = 'abstract-machine-rules:library-changed';

function notifyLibraryChanged() {
  window.dispatchEvent(new Event(MACHINE_LIBRARY_EVENT));
}

/** Default store: the browser's localStorage. */
export const localStorageStore: MachineStore = {
  async list() {
    try {
      return Object.keys(localStorage)
        .filter((k) => k.startsWith(PREFIX))
        .map((k) => k.slice(PREFIX.length))
        .sort();
    } catch {
      return [];
    }
  },
  async load(name) {
    try {
      const raw = localStorage.getItem(PREFIX + name);
      return raw ? (JSON.parse(raw) as MachineFile) : null;
    } catch {
      return null;
    }
  },
  async save(name, file) {
    localStorage.setItem(PREFIX + name, JSON.stringify(file));
    notifyLibraryChanged();
  },
  async remove(name) {
    try {
      localStorage.removeItem(PREFIX + name);
      notifyLibraryChanged();
    } catch {
      /* ignore */
    }
  },
};

/** Offer `text` to the user as a file download. */
export function downloadText(filename: string, text: string, mime = 'application/json') {
  const url = URL.createObjectURL(new Blob([text], { type: mime }));
  const a = document.createElement('a');
  a.href = url;
  a.download = filename;
  document.body.appendChild(a);
  a.click();
  a.remove();
  setTimeout(() => URL.revokeObjectURL(url), 1000);
}

/** Letters, digits, `.`, `_`, `-` only, so the file name survives any OS. */
export const safeFileName = (s: string) => s.replace(/[^A-Za-z0-9._-]+/g, '-').replace(/^-+|-+$/g, '') || 'machine';
