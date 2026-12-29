import VersoManual
import ProcessManual

open Verso.Genre.Manual

def config : RenderConfig := {
  emitTeX := false,
  emitHtmlSingle := .no,
  emitHtmlMulti := .immediately,
  htmlDepth := 2,
  sourceLink := some "https://github.com/Julian/lean-process",
  issueLink := some "https://github.com/Julian/lean-process/issues"
}

def main (args : List String) : IO UInt32 :=
  manualMain (%doc ProcessManual) (options := args) (config := config)
