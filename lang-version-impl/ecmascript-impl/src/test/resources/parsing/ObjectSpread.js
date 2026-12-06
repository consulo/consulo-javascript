function resolveEntry(entry, folder) {
    return { ...entry, at: { ...entry.at, uri: folder.uri }, ...(folder.extra || {}) };
}
const copy = { ...resolveEntry({}, {}) };
