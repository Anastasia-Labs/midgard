export const commitDaFrameStepDownPassBound = (txCount: number): number => {
  let passes = 2;
  for (let reach = 1; reach < txCount; reach *= 2) passes += 1;
  return txCount <= 0 ? 1 : passes;
};
