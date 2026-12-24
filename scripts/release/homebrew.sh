#!/bin/sh
# Print the Homebrew formula, which goes in Formula/forge.rb of
# LambdaAK/homebrew-forge: scripts/release/homebrew.sh VERSION SHA256 [URL]
set -eu
version=$1
sha=$2
url=${3:-https://github.com/LambdaAK/Forge/releases/download/v$version}
cat <<END
class Forge < Formula
  desc "Statically typed functional language with an interpreter and a native compiler"
  homepage "https://forgepl.netlify.app/"
  url "$url/forge-macos-arm64.tar.gz"
  version "$version"
  sha256 "$sha"
  license "MIT"

  depends_on arch: :arm64
  depends_on "bdw-gc"
  depends_on :macos

  conflicts_with "foundry", because: "both install a \`forge\` command"

  def install
    bin.install "bin/forge", "bin/forge_ide"
    pkgshare.install "examples"
  end

  test do
    (testpath/"sum.forge").write "let () = println (sum [1, 2, 3])"
    assert_equal "6\n", shell_output("#{bin}/forge run sum.forge")
    system bin/"forge", "build", "sum.forge"
    assert_equal "6\n", shell_output("./sum")
  end
end
END
