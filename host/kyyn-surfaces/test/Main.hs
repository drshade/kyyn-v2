-- Pure CLI parsing/routing, defaults, shared options, help and invalid arguments.
-- Does not execute KB operations or guest code.

{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Monad (forM_, unless)
import Data.List (isInfixOf)
import Kyyn.Domain.FlowInstance (flowInstanceId, CancelScope(..))
import Kyyn.Domain.Evolution (EvolutionName(..), EvolutionFilter(..), evolutionId)
import Kyyn.Domain.Git (gitRevision, gitUrl)
import Kyyn.Domain.Tap (tapName)
import Kyyn.Domain.Plugin (pluginName, connectorName, methodName)
import Kyyn.Domain.Evidence (EvidenceId(..), FetchId(..), SyncMode(..))
import Kyyn.Domain.Recipe (RecipeId(..))
import Kyyn.Domain.Recipe (DescriptionFormat(..))
import Kyyn.Domain.Secret (secretName)
import Kyyn.Surfaces.Cli
import Kyyn.Domain.Mandate (LocalCaller(..))
import Kyyn.Types.Mandate (principal)
import Options.Applicative (ParserResult(..), renderFailure)
import System.Exit (ExitCode(..))

main :: IO ()
main = do
  let selected = Selection "." Nothing Nothing Unspecified
      identity = either error id (evolutionId "abc123")
      revision = either error id (gitRevision (replicate 40 'a'))
      localFile = either error id (pluginName "local-file")
      sales = either error id (connectorName "sales")
      content = either error id (methodName "content")
      assert label condition = unless condition (fail label)
      succeeds args expected = case parseArguments args of
        Success actual -> assert ("Wrong parse: " ++ show args ++ ": " ++ show actual) (actual == expected)
        _ -> fail ("Parse failed: " ++ show args)
      refuses args = case parseArguments args of
        Failure failure -> let (_,status) = renderFailure failure "kyyn"
                           in assert ("Expected usage exit 2: " ++ show args) (status == ExitFailure 2)
        _ -> fail ("Unexpectedly accepted: " ++ show args)
  succeeds ["mcp","serve"] (Invocation selected Human (McpServe False []))
  let required = ["mcp","serve","--require-policy"]
      who = either (error . show) Impersonate (principal "alice")
  succeeds (["--as","alice"] ++ required)
    (Invocation (Selection "." Nothing Nothing who) Human (McpServe True []))
  succeeds (["--as","alice"] ++ required ++ ["--allow-tool","content","--allow-tool","echo"])
    (Invocation (Selection "." Nothing Nothing who) Human (McpServe True [content,either error id (methodName "echo")]))
  refuses (required ++ ["--allow-tool","*"])
  refuses (required ++ ["--allow-tool",""])
  refuses (["--as",""] ++ required)
  refuses (["--as","alice","--as","bob"] ++ required)
  refuses (required ++ ["--require-policy"])
  refuses ["mcp","serve","--actor","bot","--on-behalf-of","alice"]
  refuses ["web","serve","--require-policy"]
  refuses ["mcp","serve","--evolution","draft"]
  refuses ["mcp","serve","--port","80"]
  let flowId = either error id (flowInstanceId "a123")
  succeeds ["flow","start","review","--key","demo","--input","+1"]
    (Invocation selected Human (Flow (StartFlow (RecipeId "review") (Just "demo") (Just "+1"))))
  succeeds ["flow","fulfil","a123","--wait","opaque-key","--key","reply-1","--reply","7"]
    (Invocation selected Human (Flow (FulfilFlow flowId (Just "opaque-key") (Just "reply-1") "7")))
  succeeds ["flow","cancel","a123"] (Invocation selected Human (Flow (CancelFlow flowId ThisFlow)))
  succeeds ["flow","cancel","a123","--descendants"] (Invocation selected Human (Flow (CancelFlow flowId FlowAndDescendants)))
  succeeds ["flow","retry","a123"] (Invocation selected Human (Flow (RetryFlow flowId)))
  succeeds ["flow","clear","a123","a123"] (Invocation selected Human (Flow (ClearFlows [flowId,flowId] False)))
  succeeds ["flow","clear","a123","--descendants"] (Invocation selected Human (Flow (ClearFlows [flowId] True)))
  succeeds ["flow","worker","--once"] (Invocation selected Human (Flow (WorkFlows True)))
  succeeds ["flow","worker"] (Invocation selected Human (Flow (WorkFlows False)))
  succeeds ["flow","start","review"] (Invocation selected Human (Flow (StartFlow (RecipeId "review") Nothing Nothing)))
  succeeds ["flow","fulfil","a123","--reply","7"] (Invocation selected Human (Flow (FulfilFlow flowId Nothing Nothing "7")))
  refuses ["flow","show","../outside"]
  refuses ["flow","clear"]
  succeeds ["guide"] (Invocation selected Human Guide)
  succeeds ["guide","--json"] (Invocation selected Json Guide)
  refuses ["guide","unexpected"]
  succeeds ["root","show"] (Invocation selected Human (Root ShowRoot))
  succeeds ["root","query","list"] (Invocation selected Human (Root (RootQuery (ListQueries Nothing))))
  succeeds ["root","output","list"] (Invocation selected Human (Root (RootOutput ListOutputs)))
  succeeds ["root","output","show","page"] (Invocation selected Human (Root (RootOutput (ShowOutput "page"))))
  succeeds ["root","output","preview","page"] (Invocation selected Human (Root (RootOutput (PreviewOutput "page" Nothing))))
  succeeds ["root","output","publish","page","--input","{=}","--options","{ pathOverride = None Text }"]
    (Invocation selected Human (Root (RootOutput (PublishOutput "page" (Just "{=}") (Just "{ pathOverride = None Text }")))))
  succeeds ["root","query","show","history"] (Invocation selected Human (Root (RootQuery (ShowQuery "history" Nothing))))
  succeeds ["root","query","execute","history"] (Invocation selected Human (Root (RootQuery (ExecuteQuery "history" Nothing Nothing))))
  succeeds ["root","query","execute","history","--evolution","000002-draft"]
    (Invocation selected Human (Root (RootQuery (ExecuteQuery "history" Nothing (either error Just (evolutionId "000002-draft"))))))
  succeeds ["root","query","execute","history","--input","{=}","--json"]
    (Invocation selected Json (Root (RootQuery (ExecuteQuery "history" (Just "{=}") Nothing))))
  let evidenceArgs = ["evidence","show","local-file","sales","notes.txt"]
      methodArgs = ["plugin","connector","method","show","local-file","sales","content"]
  forM_ [(evidenceArgs, Evidence (ShowCurrentEvidence localFile sales (EvidenceId "notes.txt"))),
         (methodArgs, Plugin (Connector (ShowConnectorMethod localFile sales content Nothing)))] $ \(args,cmd) ->
    forM_ [0 .. length args] $ \position ->
      succeeds (take position args ++ ["--json"] ++ drop position args)
        (Invocation selected Json cmd)
  succeeds ["root","--kb","nested/kb","show","--git","/bin/git","--nix","/opt/nix/bin/nix","--json"]
    (Invocation (Selection "nested/kb" (Just "/bin/git") (Just "/opt/nix/bin/nix") Unspecified) Json (Root ShowRoot))
  succeeds ["root","tool","execute","content","--input=--json"]
    (Invocation selected Human (Root (RootTool (ExecuteTool content "--json"))))
  succeeds ["evidence","show","local-file","sales","--","--json"]
    (Invocation selected Human (Evidence (ShowCurrentEvidence localFile sales (EvidenceId "--json"))))
  succeeds ["root","schema","list"] (Invocation selected Human (Root (RootSchema (ListSchemas Nothing))))
  succeeds ["root","schema","show","Todos.Root","--evolution","abc123"]
    (Invocation selected Human (Root (RootSchema (ShowSchema "Todos.Root" (Just identity)))))
  succeeds ["root","attribute","list","--evolution","abc123"]
    (Invocation selected Human (Root (RootAttribute (ListAttributes (Just identity)))))
  succeeds ["root","attribute","show","todos"]
    (Invocation selected Human (Root (RootAttribute (ShowAttribute "todos" Nothing))))
  succeeds ["root","projection","coverage","tasks","--evolution","abc123"]
    (Invocation selected Human (Root (RootAssertion (ProjectionCoverage "tasks" (Just identity)))))
  succeeds ["root","assertion","list","todos"] (Invocation selected Human (Root (RootAssertion (ListAssertions "todos" Nothing))))
  succeeds ["root","assertion","show","todos","some/♥ id"]
    (Invocation selected Human (Root (RootAssertion (ShowAssertion "todos" "some/♥ id" Nothing))))
  succeeds ["root","entity","show","some/♥ id"]
    (Invocation selected Human (Root (RootAssertion (ShowEntity "some/♥ id" Nothing))))
  forM_ [["root","projection","coverage"],["root","collection","list"],["root","fact","list","todos"],["root","schema","show"], ["root","attribute","show"], ["root","assertion","list"],
    ["root","assertion","show","todos"], ["root","assertion","list","todos","--evolution"],
    ["root","assertion","show","todos","one","--evolution"]] refuses
  let key = either error id (secretName "JEV_TOKEN")
  succeeds ["secret","set","JEV_TOKEN"] (Invocation selected Human (Secret (SetSecret key Nothing)))
  succeeds ["secret","set","JEV_TOKEN","fixture-secret"]
    (Invocation selected Human (Secret (SetSecret key (Just (SecretArgument "fixture-secret")))))
  succeeds ["secret","list"] (Invocation selected Human (Secret ListSecrets))
  succeeds ["secret","show","JEV_TOKEN"] (Invocation selected Human (Secret (ShowSecret key)))
  succeeds ["secret","remove","JEV_TOKEN"] (Invocation selected Human (Secret (RemoveSecret key)))
  assert "Show leaks secret" (not ("fixture-secret" `isInfixOf` show (SecretArgument "fixture-secret")))
  forM_ [["secret","set","../escape","x"], ["secret","show"], ["secret","remove",""]] refuses
  succeeds ["root","recipe","list"] (Invocation selected Human (Root (RootRecipe ListRecipes)))
  forM_ [([],Tree),(["--dot"],Dot),(["--mermaid"],Mermaid)] $ \(flags,format) ->
    succeeds (["root","recipe","describe","syncTodos"] ++ flags)
      (Invocation selected Human (Root (RootRecipe (DescribeRecipe (RecipeId "syncTodos") format))))
  forM_ [["root","recipe","describe"], ["root","recipe","describe","syncTodos","--dot","--mermaid"],
    ["root","recipe","describe","syncTodos","--evolution","abc123"]] refuses
  succeeds ["root","recipe","show","syncTodos"]
    (Invocation selected Human (Root (RootRecipe (ShowRecipe (RecipeId "syncTodos")))))
  succeeds ["root","recipe","run","syncTodos"]
    (Invocation selected Human (Root (RootRecipe (RunRecipe (RecipeId "syncTodos") Nothing))))
  succeeds ["root","recipe","run","syncTodos","--input","\"October\""]
    (Invocation selected Human (Root (RootRecipe (RunRecipe (RecipeId "syncTodos") (Just "\"October\"")))))
  forM_ [["root","recipe","run","syncTodos","--input"], ["root","recipe","run","syncTodos","local-file"],
    ["root","recipe","run","syncTodos","local-file","sales","local-file"]] refuses
  refuses ["root","recipe","pending","list","syncTodos","local-file","sales"]
  forM_ [["root","recipe","show","bad-name"], ["root","recipe","pending","list","syncTodos"],
    ["root","recipe","list","--evolution","abc123"]] refuses
  succeeds ["root","tool","list"] (Invocation selected Human (Root (RootTool (ListTools Nothing))))
  succeeds ["root","tool","show","content","--evolution","abc123"]
    (Invocation selected Human (Root (RootTool (ShowTool content (Just identity)))))
  succeeds ["root","tool","execute","content","--input","[\"one.txt\"]"]
    (Invocation selected Human (Root (RootTool (ExecuteTool content "[\"one.txt\"]"))))
  forM_ [["root","tool","execute","content"], ["root","tool","show","case"],
    ["root","tool","execute","content","--input","[]","--evolution","abc123"]] refuses
  succeeds ["kb","show"] (Invocation selected Human (Kb ShowKb))
  succeeds ["kb","init"] (Invocation selected Human (Kb InitKb))
  succeeds ["plugin", "list"] (Invocation selected Human (Plugin (ListPlugins Nothing)))
  succeeds ["plugin", "show", "local-file", "--evolution", "abc123"]
    (Invocation selected Human (Plugin (ShowPlugin localFile (Just identity))))
  succeeds ["plugin", "guide", "local-file"] (Invocation selected Human (Plugin (ReadPluginGuide (InstalledGuide localFile) Nothing)))
  let community = either error id (tapName "community")
      source = either error id (gitUrl "file:///catalogue")
  succeeds ["tap", "list"] (Invocation selected Human (Tap ListTaps))
  succeeds ["tap", "add", "community", "--from", "file:///catalogue"] (Invocation selected Human (Tap (AddTap community source)))
  succeeds ["tap", "update"] (Invocation selected Human (Tap (UpdateTaps Nothing)))
  succeeds ["tap", "update", "community"] (Invocation selected Human (Tap (UpdateTaps (Just community))))
  succeeds ["plugin", "search", "calendar"] (Invocation selected Human (Plugin (SearchPlugins "calendar")))
  succeeds ["plugin", "install", "community/local-file", "--evolution", "abc123"]
    (Invocation selected Human (Plugin (InstallAvailablePlugin identity community localFile)))
  succeeds ["plugin", "guide", "community/local-file"]
    (Invocation selected Human (Plugin (ReadPluginGuide (AvailableGuide community localFile) Nothing)))
  forM_ [["tap","add","../bad","--from","file:///catalogue"], ["plugin","install","community/local-file"],
    ["plugin","install","community/local-file","--from","file:///catalogue","--evolution","abc123"]] refuses
  refuses ["plugin", "guide", "../bad"]
  succeeds ["plugin","install","--evolution","abc123","--from","./plugins/local-file"]
    (Invocation selected Human (Plugin (InstallPlugin identity "./plugins/local-file" Nothing)))
  succeeds ["--kb","nested/kb","--json","plugin","install","--evolution","abc123","--from","file:///repo","--path","plugins/local-file"]
    (Invocation (Selection "nested/kb" Nothing Nothing Unspecified) Json (Plugin (InstallPlugin identity "file:///repo" (Just "plugins/local-file"))))
  refuses ["plugin","install","--from","./plugins/local-file"]
  refuses ["plugin","install","--evolution","../bad","--from","./plugins/local-file"]
  succeeds ["plugin","connector","list","local-file"]
    (Invocation selected Human (Plugin (Connector (ListConnectors localFile Nothing))))
  succeeds ["plugin","connector","schema","show","local-file","--evolution","abc123"]
    (Invocation selected Human (Plugin (Connector (ShowConnectorSchema localFile (Just identity)))))
  succeeds ["evidence","fetch","local-file","sales"]
    (Invocation selected Human (Evidence (FetchConnector localFile sales Nothing ContinueSync)))
  succeeds ["evidence","fetch","local-file","sales","--options","{ limit = 3 }"]
    (Invocation selected Human (Evidence (FetchConnector localFile sales (Just "{ limit = 3 }") ContinueSync)))
  succeeds ["evidence","fetch","local-file","sales","--restart-sync"]
    (Invocation selected Human (Evidence (FetchConnector localFile sales Nothing RestartSync)))
  succeeds ["plugin","connector","show","local-file","sales"]
    (Invocation selected Human (Plugin (Connector (ShowConnector localFile sales Nothing))))
  succeeds ["plugin","connector","login","local-file","sales"]
    (Invocation selected Human (Plugin (Connector (LoginConnector localFile sales))))
  refuses ["plugin","connector","login","local-file","sales","--evolution","abc123"]
  refuses ["evidence","fetch","local-file","sales","--options"]
  succeeds ["plugin","connector","method","list","local-file","sales","--evolution","abc123"]
    (Invocation selected Human (Plugin (Connector (ListConnectorMethods localFile sales (Just identity)))))
  succeeds ["plugin","connector","method","show","local-file","sales","content"]
    (Invocation selected Human (Plugin (Connector (ShowConnectorMethod localFile sales content Nothing))))
  succeeds ["plugin","connector","method","execute","local-file","sales","content","--input","\"one.txt\""]
    (Invocation selected Human (Plugin (Connector (ExecuteConnectorMethod localFile sales content "\"one.txt\""))))
  refuses ["plugin","connector","method","execute","local-file","sales","content","--input","\"one.txt\"","--evolution","abc123"]
  refuses ["plugin","connector","method","execute","local-file","sales","content"]
  refuses ["plugin","connector","method","show","local-file","sales","case"]
  refuses ["evidence","history","list","local-file","sales"]
  succeeds ["evidence","list","local-file","sales"]
    (Invocation selected Human (Evidence (ListCurrentEvidence localFile sales)))
  succeeds ["evidence","show","local-file","sales","notes.txt"]
    (Invocation selected Human (Evidence (ShowCurrentEvidence localFile sales (EvidenceId "notes.txt"))))
  succeeds ["evidence","show","local-file","sales","--all","--expect-fetch","abc"]
    (Invocation selected Human (Evidence (ShowAllEvidence localFile sales (Just (FetchId "abc")))))
  succeeds ["evidence","show","local-file","sales","--all"]
    (Invocation selected Human (Evidence (ShowAllEvidence localFile sales Nothing)))
  refuses ["evidence","show","local-file","sales","notes.txt","--all"]
  refuses ["evidence","show","local-file","sales","notes.txt","--expect-fetch","abc"]
  refuses ["evidence","show","local-file","sales","--all","--expect-fetch",""]
  forM_ [["evidence","show","local-file","sales"], ["evidence","show","local-file","sales",""],
    ["evidence","show","local-file","sales","notes.txt","--evolution","abc123"]] refuses
  forM_ [["evidence","list"], ["evidence","list","local-file"],
    ["evidence","list","local-file","sales","--since","first"],
    ["evidence","list","local-file","sales","--evolution","abc123"]] refuses
  refuses ["evidence","change","list","local-file","sales","--since","first"]
  succeeds ["evidence","clear","local-file","sales"]
    (Invocation selected Human (Evidence (ClearEvidence localFile sales)))
  forM_ [["evidence","fetch","local-file","sales","--evolution","abc123"],
    ["plugin","connector","fetch","local-file","sales"],
    ["evidence","fetch","local-file",""],
    ["evidence","change","list","local-file","sales","--since",""],
    ["evidence","clear","local-file",""]] refuses
  succeeds ["root","check"] (Invocation selected Human (Root CheckRoot))
  succeeds ["--kb","knowledge/sales","--json","--git","/bin/git",
    "--nix","/opt/nix/bin/nix","evolution","list","--exclude-drafts"]
    (Invocation (Selection "knowledge/sales"
      (Just "/bin/git") (Just "/opt/nix/bin/nix") Unspecified) Json (Evolution (ListEvolutions ExcludeDrafts)))
  let alice = either (error . show) Impersonate (principal "alice")
  succeeds ["--as","alice","mandate","show"] (Invocation (Selection "." Nothing Nothing alice) Human ShowMandate)
  succeeds ["--operator","mandate","show"] (Invocation (Selection "." Nothing Nothing LocalOperator) Human ShowMandate)
  forM_ [["--as","alice","--operator"],["--operator","--as","alice"],["--as",""],["--as","alice","--as","bob"]]
    (\options -> refuses (options ++ ["mandate","show"]))
  succeeds ["evolution","list"] (Invocation selected Human (Evolution (ListEvolutions AllEvolutions)))
  succeeds ["guest","module","list"] (Invocation selected Human (Guest Nothing ListGuestModules))
  succeeds ["guest","module","show","Kyyn.Edit"] (Invocation selected Human (Guest Nothing (ShowGuestModule "Kyyn.Edit")))
  succeeds ["guest","symbol","show","Kyyn.Evolution.>=>"]
    (Invocation selected Human (Guest Nothing (ShowGuestSymbol "Kyyn.Evolution.>=>")))
  forM_ [(["module","list"],ListGuestModules),
    (["module","show","Kyyn.Workspace.Evolution"],ShowGuestModule "Kyyn.Workspace.Evolution"),
    (["symbol","show","Kyyn.Workspace.Target.todos"],ShowGuestSymbol "Kyyn.Workspace.Target.todos")] $ \(args,request) -> do
      succeeds (["--kb","nested/kb","--nix","/bin/nix","--json","guest"] ++ args ++ ["--evolution","abc123"])
        (Invocation (Selection "nested/kb" Nothing (Just "/bin/nix") Unspecified) Json (Guest (Just identity) request))
      refuses (["guest"] ++ args ++ ["--evolution","../invalid"])
  succeeds ["evolution","new","September"]
    (Invocation selected Human (Evolution (NewEvolution (EvolutionName "September") Nothing Nothing False)))
  succeeds ["evolution","new","September","--before",replicate 40 'a']
    (Invocation selected Human (Evolution (NewEvolution (EvolutionName "September") (Just revision) Nothing False)))
  succeeds ["evolution","new","September","--recipe","mail"]
    (Invocation selected Human (Evolution (NewEvolution (EvolutionName "September") Nothing (Just (RecipeId "mail")) False)))
  refuses ["evolution","new","September","--recipe","../mail"]
  forM_ [("show",ShowEvolution),("check",CheckEvolution),
    ("ready",ReadyEvolution),("draft",DraftEvolution),("accept",AcceptEvolution)] $
    \(verb,constructor) -> do
      succeeds ["evolution",verb,"abc123"] (Invocation selected Human (Evolution (constructor identity)))
      let numbered = either error id (evolutionId "000001-add-review-status")
      succeeds ["evolution",verb,"000001-add-review-status"] (Invocation selected Human (Evolution (constructor numbered)))
  forM_ [["evolution","evaluate","abc123"],["root","delete"],["evolution","accept"],["evolution","accept","Monthly"],
    ["evolution","new",""],["evolution","new","example","--before","HEAD"],
    ["--repository",".","root","show"],
    ["plugin","install"], ["plugin","install","--from"], ["root","show","extra"]] refuses
  forM_ [[],["root"],["evolution"],["--help"],["evolution","accept","--help"]] $ \args ->
    case parseArguments args of
      Failure failure -> do
        let (message,status) = renderFailure failure "kyyn"
        assert "Help omitted usage" ("Usage:" `isInfixOf` message)
        assert "Wrong help exit status"
          (status == if "--help" `elem` args then ExitSuccess else ExitFailure 2)
      _ -> fail ("Expected help: " ++ show args)
  forM_ [([], ["kb", "root", "evolution", "guest", "plugin", "evidence"]), (["plugin"], ["install", "list", "show", "guide", "connector"]),
    (["evidence"], ["fetch", "list", "show", "clear"]), (["plugin", "connector"], ["list", "schema"]),
    (["kb"], ["init", "show"]), (["root"], ["show", "check"]),
    (["guest"], ["module", "symbol"]), (["guest", "module"], ["list", "show"]),
    (["evolution"], ["new", "list", "accept"]),
    (["root", "unknown"], ["show", "check"])] $ \(args,commands) ->
    case parseArguments args of
      Failure failure -> do
        let (message,status) = renderFailure failure "kyyn-v2"
        assert "Incomplete or invalid command should exit 2" (status == ExitFailure 2)
        assert "Help omitted command list" ("Available commands:" `isInfixOf` message)
        forM_ commands $ \command ->
          assert ("Help omitted " ++ command) (("  " ++ command ++ " ") `isInfixOf` message)
      _ -> fail ("Expected command help: " ++ show args)
  putStrLn "CLI selection, command routing, refusals and help passed."
