module Main where

import Test.Hspec
import qualified LexerSpec
import qualified ParserSpec
import qualified SemanticSpec
import qualified BytecodeSpec
import qualified VMSpec
import qualified DemoSpec
import qualified CompilerSpec
import qualified GridWorldSpec
import qualified SimStateSpec
import qualified GUIPanelSpec
import qualified CompilerStagesSpec
import qualified CompilationStatsSpec
import qualified ExecutionWorkerSpec
import qualified ApiIntegrationSpec
import qualified LanguageManualSpec
import qualified ApiCatalogSpec
import qualified ApiCatalogCompilerSpec
import qualified LinkBuildSpec
import qualified SourceLinkSpec
import qualified ErrorReportSpec
main :: IO ()
main = hspec $ do
  LexerSpec.spec
  DemoSpec.spec

  ParserSpec.spec
  SemanticSpec.spec
  BytecodeSpec.spec

  CompilerSpec.spec -- Integration test for the whole pipeline

  VMSpec.spec

  GridWorldSpec.spec
  SimStateSpec.spec

  GUIPanelSpec.spec
  CompilerStagesSpec.spec
  CompilationStatsSpec.spec
  ExecutionWorkerSpec.spec
  ApiIntegrationSpec.spec
  LanguageManualSpec.spec
  ApiCatalogSpec.spec
  ApiCatalogCompilerSpec.spec
  LinkBuildSpec.spec
  SourceLinkSpec.spec
  ErrorReportSpec.spec