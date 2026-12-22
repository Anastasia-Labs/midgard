/** Shows the next part of a list that goes on into the past. */
export const More = ({
  pages: { hasNextPage, isFetchingNextPage, fetchNextPage },
  children,
}: {
  readonly pages: {
    readonly hasNextPage: boolean;
    readonly isFetchingNextPage: boolean;
    readonly fetchNextPage: () => unknown;
  };
  readonly children: string;
}) =>
  hasNextPage ? (
    <button
      type="button"
      className="button-quiet"
      disabled={isFetchingNextPage}
      onClick={() => void fetchNextPage()}
    >
      {isFetchingNextPage ? "Loading" : children}
    </button>
  ) : null;
