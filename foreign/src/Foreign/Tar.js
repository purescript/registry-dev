import { listSync } from "tar";

// get toplevel directory in tar
export const getToplevelDirImpl = (filename) => () => {
  var entries = [];
  listSync({
    file: filename,
    filter: (path, _) => {
      var topLevel = /^[^\/]+\/$/;
      return topLevel.exec(path);
    },
    onEntry: (entry) => {
      entries.push(entry.path);
    },
  });
  return entries;
};
