# fzf needs terminal stdin to walk. Keep its NUL-separated paths off the PTY,
# which otherwise transforms output (especially on Windows).
def main [destination: string, skip: string] {
  ^fzf --walker=file,dir,hidden $"--walker-skip=($skip)" --no-sort --filter= --print0 out> $destination
}
