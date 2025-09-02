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

-- notes:
-- newtype Meta = Meta { Meta -> Map Text MetaValue
-- unMeta :: M.Map Text MetaValue }
-- data Pandoc = Pandoc Meta [Block]
--               deriving (Pandoc -> Pandoc -> Bool

-- user defined meta data
many1Till :: Parser a -> Parser b -> Parser [a]
many1Till p end = (:) <$> p <*> manyTill p end

pUserVariable :: Parser (Text, Text)
pUserVariable = pre *> ((,) <$> key <*> value)
  where
    pre = string "#+" *> many space
    key = Data.Text.pack <$> many1Till anyChar (try $ char ':')
    value = Data.Text.pack <$> (many space *> many1Till anyChar eof)

qUserVariables :: Block -> [(Text, Text)]
qUserVariables (RawBlock _ text) =
  case parse pUserVariable "" text of
    Right v -> [v]
    _ -> []
qUserVariables _ = []

-- typsetting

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

main :: IO ()
main = do
  template <- runIOorExplode getTemplateOrError
  doc <- T.readFile "resume.org" >>= runIOorExplode . readOrg def
  let userVariables = makeContext $ query qUserVariables doc
  pdfResult <- runIOorExplode $
    makePDF' (writerOptions template userVariables) doc
  either (BL.putStr) (BL.writeFile "resume.pdf") pdfResult
