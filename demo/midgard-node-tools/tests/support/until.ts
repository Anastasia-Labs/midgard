export const pause = (ms: number) =>
  new Promise((resolve) => setTimeout(resolve, ms));

export const until = async (condition: () => boolean, timeoutMs = 5_000) => {
  const deadline = Date.now() + timeoutMs;
  while (!condition()) {
    if (Date.now() >= deadline)
      throw new Error("supervisor condition timed out");
    await pause(10);
  }
};
