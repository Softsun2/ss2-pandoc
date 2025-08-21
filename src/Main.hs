{-# LANGUAGE OverloadedStrings #-}

module Main where

import Data.ByteString.Lazy as BL
import Data.Map.Strict (fromList)
import Data.Text (Text)
import Data.Text.IO as T
import Text.DocTemplates.Internal (Context, toContext)
import Text.Pandoc
import Text.Pandoc.PDF

getTemplateOrError :: (PandocMonad m) => m (Template Text)
getTemplateOrError = either (error . show) id
  <$> (getTemplate "template.html"
       >>= (runWithDefaultPartials . compileTemplate ""))

makeContext :: [(Text, Text)] -> Context Text
makeContext = toContext . fromList

options :: Template Text -> WriterOptions
options template = def { writerTemplate = Just template
                       , writerVariables = makeContext [("css", "style.css")]
                       , writerSectionDivs = True }

main :: IO ()
main = do
  template <- runIOorExplode getTemplateOrError
  doc <- T.readFile "resume.org" >>= runIOorExplode . readOrg def
  pdfResult <- runIOorExplode (makePDF "weasyprint" [] (writeHtml5String) (options template) doc)
  either (BL.putStr) (BL.writeFile "resume.pdf") pdfResult
