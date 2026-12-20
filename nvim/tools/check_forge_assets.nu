const repository_root = path self | path dirname | path dirname | path dirname
const asset_manifests = [
  nvim/plugins/forge/rust/crates/forge-syntax/grammar/manifest.json
  nvim/plugins/forge/rust/crates/forge-syntax/query/manifest.json
  nvim/plugins/forge/rust/vendor/grammar-manifest.json
]

def verify-asset [root: path, entry: record] {
  let components = $entry.path | path split
  if ($components | any {|part| $part == ".." or $part == "/" or ($part | str contains ":") }) {
    error make {msg: $"Asset path leaves its package: ($entry.path)"}
  }
  let path = $root | path join $entry.path
  if not ($path | path exists) {
    error make {msg: $"Vendored asset is missing: ($path)"}
  }
  if (open --raw $path | hash sha256) != $entry.sha256 {
    error make {msg: $"Vendored asset digest differs: ($path)"}
  }
}

def main [] {
  cd $repository_root
  mut asset_count = 0
  for manifest_path in $asset_manifests {
    let manifest = open $manifest_path
    let root = $manifest_path | path dirname
    if $manifest.version != 1 {
      error make {msg: $"Unsupported asset manifest version: ($manifest_path)"}
    }
    if "grammar" in ($manifest | columns) {
      for grammar in $manifest.grammar {
        for entry in $grammar.files {
          verify-asset ($root | path join $grammar.name) $entry
          $asset_count += 1
        }
      }
    } else {
      for entry in $manifest.file {
        verify-asset ($root | path dirname) $entry
        $asset_count += 1
      }
    }
  }
  print $"Verified ($asset_count) vendored Forge assets."
}
