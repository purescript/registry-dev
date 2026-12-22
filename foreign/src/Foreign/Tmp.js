import { setGracefulCleanup, dirSync } from "tmp";

setGracefulCleanup();

export const mkScopedDir = () => dirSync({ keep: true }).name;

export const mkTmpDirImpl = () => {
  const tmpobj = dirSync({ template: 'XXXXXX' });
  return tmpobj.name;
};
