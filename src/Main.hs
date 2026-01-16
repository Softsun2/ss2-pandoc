{-# LANGUAGE OverloadedStrings #-}

module Main where

import qualified Data.ByteString.Lazy as BL
import           Data.Char (isSpace)
import           Data.Map.Strict (fromList)
import           Data.Maybe
import           Data.Text (Text, pack)
import qualified Data.Text.IO as T
import           System.Environment
import           System.Exit
import           Text.DocTemplates.Internal (Context, toContext)
import           Text.Pandoc
import           Text.Pandoc.PDF
import           Text.Pandoc.Walk
import           Text.Parsec
import qualified Text.Parsec.String as S
import           Text.Parsec.Text (Parser)

-- user defined template variables
pUserVariable :: Parser (Text, Text)
pUserVariable = pre *> ((,) <$> (key <* colon) <*> value) <* eof
  where
    trim = flip (<*) $ spaces
    pre = trim $ string "#+"
    key = pack <$> (trim $ many1 letter)
    notSpace = satisfy $ not . isSpace
    value = pack . unwords <$> (many1 (trim $ many1 notSpace))
    colon = trim $ char ':'

qUserVariables :: Block -> [(Text, Text)]
qUserVariables (RawBlock _ text) =
  case parse pUserVariable "" text of
    Right v -> [v]
    _ -> []
qUserVariables _ = []

-- typesetting
ragRule :: Int -> Block -> Block
ragRule ragLen (Plain is) = Plain . snd $ foldr f (0, []) is
  where
    nbsp = RawInline (Format "html") "&nbsp;"
    unbreakSpace i (c, agg) = ( c + 1
                              , (if c < ragLen - 1 then nbsp else i) : agg )
    f :: Inline -> (Int, [Inline]) -> (Int, [Inline])
    f i | i == Space || i == SoftBreak = unbreakSpace i
        | otherwise = \(c, agg) -> (c, i : agg)
ragRule _ b = b

wRagRule :: Block -> Block
wRagRule = ragRule 3

-- pandoc config
makeContext :: [(Text, Text)] -> Context Text
makeContext = toContext . fromList

makeWriterOptions :: Template Text -> Maybe FilePath -> Context Text -> WriterOptions
makeWriterOptions template css userVariables =
  def { writerTemplate = Just template
      , writerVariables =
          makeContext (maybe [] (\p -> [("css", pack p)]) css)
          <> userVariables
      , writerSectionDivs = True }

-- Parse args
word :: S.Parser String
word = many1 $ satisfy $ not . isSpace

positional :: S.Parser String
positional = many anonOpt *> spaces *> word
  where anonOpt = () <$ string "--" *> word *> spaces *> word

mkPosParser :: String -> (String -> a) -> S.Parser a
mkPosParser msg = flip (<$>) (positional <?> msg)

mkOptParser :: String -> (String -> a) -> S.Parser (Maybe a)
mkOptParser key f = (Just . f <$> try pOpt) <|> (return Nothing)
  where
    pKey = string $ "--" ++ key
    pOpt = manyTill anyChar (try pKey) *> spaces *> word

usage :: IO ()
usage =
  putStrLn "Usage: ss2-pandoc [-h] [in-org-file out-html-file]" *>
  exitWith ExitSuccess

parseOrExit :: S.Parser a -> String -> IO a
parseOrExit p = either (error . show) return . parse p ""

-- IO
getTemplate' :: (PandocMonad m) => FilePath -> m (Template Text)
getTemplate' templatePath = either (error . show) id
  <$> (getTemplate templatePath
       >>= (runWithDefaultPartials . compileTemplate ""))

makePDF' :: WriterOptions
         -> Pandoc
         -> PandocIO (Either BL.ByteString BL.ByteString)
makePDF' = makePDF "weasyprint" [] writeHtml5String

runPandoc :: [String] -> IO ()
runPandoc argv | argv == ["-h"] || argv == ["--help"] = usage
               | otherwise = do
                   -- arg parsing
                   let args = unwords argv
                       positionals = ((,) <$> mkPosParser "in-org-file" id
                                          <*> mkPosParser "out-html-file" id)
                                     <* notFollowedBy (lookAhead positional)

                   (inOrg, outHtml) <- parseOrExit positionals args
                   templatePath <- parseOrExit (mkOptParser "template" id) args
                   cssPath <- parseOrExit (mkOptParser "styles" id) args

                   template <- runIOorExplode $ fromMaybe
                     (compileDefaultTemplate "html")
                     (getTemplate' <$> templatePath)
                   doc <- T.readFile inOrg >>= runIOorExplode . readOrg def

                   let userVariables = makeContext $ query qUserVariables doc
                       writerOptions = makeWriterOptions template cssPath userVariables
                       doc' = walk wRagRule doc

                   T.writeFile outHtml =<< (runIOorExplode $ writeHtml5String writerOptions doc')

main :: IO ()
main = getArgs >>= runPandoc
