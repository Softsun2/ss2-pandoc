module Main where
import Data.Text (Text)
import Data.Text.IO as T
import Text.Pandoc

-- pandoc resume.org -o resume.pdf -t html --pdf-engine weasyprint --css style.css --template template.html --lua-filter filter.lua --section-divs

getTemplateOrError :: (PandocMonad m) => m (Template Text)
getTemplateOrError = either (error . show) id
  <$> (getTemplate "template.html"
       >>= (runWithDefaultPartials . compileTemplate ""))

main :: IO ()
main = do
  template <- runIOorExplode getTemplateOrError
  doc <- T.readFile "resume.org" >>= runIOorExplode . readOrg def
  let options = def { writerTemplate = Just template }
  T.putStrLn =<< runIOorExplode (writeHtml5String options doc)
