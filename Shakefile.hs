{-# LANGUAGE RecordWildCards, BlockArguments #-}
import Prelude

import Clash.Shake
import Clash.Shake.Xilinx as Xilinx
import qualified Clash.Shake.F4PGA as F4PGA
import Clash.Shake.ECP5 as ECP5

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

    let boards =
            [ ("nexys-a7-50t", "nexys-a7-50t", Xilinx.vivado nexysA750T)
            , ("nexys-a7-50t.f4pga", "nexys-a7-50t", F4PGA.xilinx7 nexysA750T)
            , ("ulx3s-85f", "ulx3s", ECP5.ecp5 "85k")
            ]

    for_ boards \(name, targetName, synth) -> do
        let targetDir = "target" </> targetName
        SynthKit{..} <- synth kit (outDir </> name </> "synth") "Top" do
            staticFiles targetDir
        mapM_ (uncurry $ nestedPhony name) $
            ("bitfile", need [bitfile]):phonies
