{-# LANGUAGE OverloadedStrings #-}

module Main where

import Data.ByteString.Lazy as BL
import Data.Map.Strict (fromList)
import Data.Text (Text, pack)
import Data.Text.IO as T
import Text.DocTemplates.Internal (Context, toContext)
import Text.Pandoc
import Text.Pandoc.PDF
import Text.Pandoc.Walk
import Text.Parsec
import Text.Parsec.Text (Parser)
import Data.Char (isSpace)

-- user defined template variables
pUserVariable :: Parser (Text, Text)
pUserVariable = pre *> ((,) <$> (key <* colon) <*> value) <* eof
  where
    trim = flip (<*) $ spaces
    pre = trim $ string "#+"
    key = Data.Text.pack <$> (trim $ many1 letter)
    notSpace = satisfy $ not . isSpace
    value = Data.Text.pack . unwords <$> (many1 (trim $ many1 notSpace))
    colon = trim $ char ':'

qUserVariables :: Block -> [(Text, Text)]
qUserVariables (RawBlock _ text) =
  case parse pUserVariable "" text of
    Right v -> [v]
    _ -> []
qUserVariables _ = []

-- typesetting
ragRule :: Int -> Block -> Block
ragRule ragLen (Plain is) = Plain . snd $ Prelude.foldr f (0, []) is
  where
    nbsp = RawInline (Format "html") "&nbsp;"
    unbreakSpace i (c, agg) = ( c + 1
                              , (if c < ragLen - 1 then nbsp else i) : agg )
    f :: Inline -> (Int, [Inline]) -> (Int, [Inline])
    f i | i == Space || i == SoftBreak = unbreakSpace i
        | otherwise = \(c, agg) -> (c, i : agg)
ragRule _ b = b

-- pandoc config
makeContext :: [(Text, Text)] -> Context Text
makeContext = toContext . fromList

writerOptions :: Template Text -> Context Text -> WriterOptions
writerOptions template userVariables =
  def { writerTemplate = Just template
      , writerVariables = makeContext [("css", "style.css")] <> userVariables
      , writerSectionDivs = True }

-- IO
getTemplateOrError :: (PandocMonad m) => m (Template Text)
getTemplateOrError = either (error . show) id
  <$> (getTemplate "template.html"
       >>= (runWithDefaultPartials . compileTemplate ""))

makePDF' :: WriterOptions -> Pandoc -> PandocIO (Either ByteString ByteString)
makePDF' = makePDF "weasyprint" [] writeHtml5String

toDoc :: Text -> PandocIO Pandoc
toDoc = (<$>) (walk $ ragRule 3) . readOrg def

main :: IO ()
main = do
  template <- runIOorExplode getTemplateOrError
  doc <- T.readFile "resume.org" >>= runIOorExplode . toDoc
  let userVariables = makeContext $ query qUserVariables doc
  pdfResult <- runIOorExplode $
    makePDF' (writerOptions template userVariables) doc
  either (BL.putStr) (BL.writeFile "resume.pdf") pdfResult
