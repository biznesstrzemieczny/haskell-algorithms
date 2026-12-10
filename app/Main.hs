module Main (main) where

import Control.Monad (unless, when)
import System.IO (hFlush, hIsTerminalDevice, isEOF, stdin, stdout)

import HaskLab.Audit (Audit, Reportable (..), runAudit)
import HaskLab.Engine (analyzeNumber, pythagorean)
import HaskLab.Query (Command (..), evalQuery, parseCommand)

-- start programu: powitanie i petla REPL z wylaczonym sledzeniem
main :: IO ()
main = do
  putStrLn "HaskLab (wariant D). Wpisz :help, aby zobaczyc komendy."
  replLoop False

-- petla REPL: czyta linie, wykonuje polecenie i wola sie znowu; traceOn = czy pokazywac [AUDIT]
replLoop :: Bool -> IO ()
replLoop traceOn = do
  putStr "hasklab> "
  hFlush stdout
  eof <- isEOF
  if eof
    then putStrLn ""
    else do
      line <- getLine
      echoIfRedirected line
      case parseCommand line of
        Left err -> do
          putStrLn ("[BLAD] " ++ err)
          replLoop traceOn
        Right CmdQuit -> return ()
        Right CmdHelp -> do
          putStr helpText
          replLoop traceOn
        Right (CmdTrace newTrace) -> do
          putStrLn ("[INFO] Sledzenie monady Audit: " ++ (if newTrace then "WLACZONE" else "WYLACZONE"))
          replLoop newTrace
        Right (CmdAnalyze n) -> do
          printAudited traceOn (analyzeNumber n)
          replLoop traceOn
        Right (CmdPythagorean n) -> do
          printAudited traceOn (pythagorean n)
          replLoop traceOn
        Right (CmdQuery q) -> do
          printAudited traceOn (evalQuery q)
          replLoop traceOn

-- wypisuje dowolny wynik: linie [AUDIT] (gdy sledzenie wlaczone) i Wynik: ...
printAudited :: Reportable a => Bool -> Audit a -> IO ()
printAudited traceOn audit = do
  let (result, logs) = runAudit audit
  when traceOn (mapM_ (\entry -> putStrLn ("[AUDIT] " ++ entry)) logs)
  putStrLn ("Wynik: " ++ toReport result)

-- przy ./hasklab < EXAMPLES.txt powtarza wczytana linie, zeby wyjscie wygladalo jak sesja
echoIfRedirected :: String -> IO ()
echoIfRedirected line = do
  interactive <- hIsTerminalDevice stdin
  unless interactive (putStrLn line)

-- tekst wypisywany przez :help
helpText :: String
helpText =
  unlines
    [ "Komendy:"
    , "  <list|count|sum|max> take <k> <primes|fib|nat> [ONP]"
    , "  <list|count|sum|max> upto <lim> <primes|fib|nat> [ONP]"
    , "      ONP: prime, palindrome <b>, mod <m> <r>, balanced, nonmono, NOT, AND, OR"
    , "      np. list take 5 primes palindrome 10 mod 4 1 AND"
    , "  analyze <n>        profil liczby n"
    , "  pythagorean <n>    pierwotna trojka pitagorejska o obwodzie <= n (wariant D)"
    , "  :trace on|off      wlacza/wylacza dziennik [AUDIT]"
    , "  :help              ta pomoc"
    , "  :quit              koniec"
    ]
