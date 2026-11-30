{-# LANGUAGE RecordWildCards, BlockArguments #-}
import Prelude

import Clash.Shake

import Development.Shake
import Development.Shake.FilePath
import Data.Traversable (for)
import Data.Foldable (for_)

outDir :: FilePath
outDir = "_build"

main :: IO ()
main = shakeArgs shakeOptions{ shakeFiles = outDir } do
    useConfig "build.mk"

    phony "clean" do
        putNormal $ "Cleaning files in " <> outDir
        removeFilesAfter outDir [ "//*" ]

    (clash, kit) <- clashRules (outDir </> "clash") Verilog
        [ "src" ]
        "Morse"
        [ "-Wno-partial-type-signatures"
        , "-fplugin=Protocols.Plugin"
        ] $
        return ()
    phony "clashi" $ clash ["--interactive", "src/Morse.hs"]
