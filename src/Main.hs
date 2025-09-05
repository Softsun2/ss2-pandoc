{-# LANGUAGE OverloadedStrings #-}

module Main where

import qualified Data.ByteString.Lazy as BL
import           Data.Char (isSpace)
import           Data.Map.Strict (fromList)
import           Data.Text (Text, pack)
import qualified Data.Text.IO as T
import           System.Environment
import           System.Exit
import           Text.DocTemplates.Internal (Context, toContext)
import           Text.Pandoc
import           Text.Pandoc.PDF
import           Text.Pandoc.Walk
import           Text.Parsec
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

makeWriterOptions :: Template Text -> Context Text -> WriterOptions
makeWriterOptions template userVariables =
  def { writerTemplate = Just template
      , writerVariables = makeContext [("css", "style.css")] <> userVariables
      , writerSectionDivs = True }

-- IO
getTemplate' :: (PandocMonad m) => m (Template Text)
getTemplate' = either (error . show) id
  <$> (getTemplate "template.html"
       >>= (runWithDefaultPartials . compileTemplate ""))

makePDF' :: WriterOptions
         -> Pandoc
         -> PandocIO (Either BL.ByteString BL.ByteString)
makePDF' = makePDF "weasyprint" [] writeHtml5String

parseArgs :: [String] -> IO [String]
parseArgs as | as == [] || as == ["-h"] || length as /= 2 = usage >> exit
             | otherwise = return as
  where
    usage = putStrLn "Usage: ss2-pandoc [-h] [in-org-file out-pdf-file]"
    exit = exitWith ExitSuccess

main :: IO ()
main = do
  [inOrg, outPdf] <- getArgs >>= parseArgs
  template <- runIOorExplode getTemplate'
  doc <- T.readFile inOrg >>= runIOorExplode . readOrg def
  let userVariables = makeContext $ query qUserVariables doc
      writerOptions = makeWriterOptions template userVariables
      doc' = walk wRagRule doc
  pdfResult <- runIOorExplode $ makePDF' writerOptions doc'
  either (BL.putStr) (BL.writeFile outPdf) pdfResult
