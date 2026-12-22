export const signal = pid => name => () => {
  // kill(0, ...) targets our own group and kill(-1, ...) targets every process.
  if (!Number.isInteger(pid) || pid <= 1) throw new RangeError("Invalid process group");
  try {
    return process.kill(-pid, name);
  } catch (error) {
    if (error.code === "ESRCH") return false;
    throw error;
  }
};
