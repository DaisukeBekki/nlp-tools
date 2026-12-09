module Text.Juman (
  JumanData(..),
  callJuman
  ,text2jumanLine
  ,file2jumanLine
  ,text2jumanData
  ,file2jumanData
  ,text2jumanData'
  ,file2jumanData'
  ,fromText
  ,fromFile
  ,jumanParser
  ,jumanLine
  ,printJumanData
  ,jumanLight
  ) where

import qualified System.Environment as E --base
import qualified Data.Text as T          --text
import qualified Data.Text.IO as T       --text
import qualified Shelly as S             --shelly
import Text.Parsec      --parsec
import Text.Parsec.Text --parsec
--import Text.Distiller (cleanse)          --juman-tools

-- | コマンドライン引数で指定したファイルをJuman++で解析し、結果を標準出力に返す。
callJuman :: IO()
callJuman = do
  (filepath:_) <- E.getArgs
  jumanData <- S.shelly $ file2jumanData filepath
  mapM_ printJumanData jumanData

-- | Deprecated.  Use text2jumanLine instead.
-- | テキストに対しJuman++を呼び出し、分析行のリストを返す。
fromText :: T.Text -> IO([T.Text])
fromText text = do
  jumanOutput <- S.shelly $ S.silently $ S.escaping False $ S.cmd $ S.fromText $ T.concat ["echo ", text, " | jumanpp "]
  return $ filter (/= T.empty) $ T.lines jumanOutput

-- | Deprecated.  Use file2jumanLine instead.
-- | ファイル内のテキストに対しJuman++を呼び出し、分析行のリストを返す。
fromFile :: FilePath -> IO([T.Text])
fromFile filepath = do
  jumanOutput <- S.shelly $ S.silently $ S.escaping False $ S.cmd $ S.fromText $ T.concat ["cat ", T.pack filepath, " | nkf -w | jumanpp "]
  return $ filter (/= T.empty) $ T.lines jumanOutput

{-
-- | テキストに対しJuman++を呼び出し、分析行のリスト（[JumanData]型）を返す。
text2JumanData :: T.Text -> IO([JumanData])
text2JumanData text = do
  lns <- fromText text
  return $ map jumanParser lns
-}

{-- | catするとcleanseできない
-- | T.Textだとnkfできない、という問題をどうするか
-}

-- | テキスト(UTF8, Linux CR)に対しJuman++を呼び出し、分析行を返す。
text2jumanLine :: T.Text -> S.Sh(T.Text)
text2jumanLine text = S.silently $ S.escaping False $ S.cmd $ S.fromText $ T.concat ["echo ", text, " | jumanpp "]

-- | ファイル内のテキストに対しJuman++を呼び出し、分析行を返す。
file2jumanLine :: FilePath -> S.Sh(T.Text)
file2jumanLine filepath = S.silently $ S.escaping False $ S.cmd $ S.fromText $ T.concat ["cat ", T.pack filepath, " | nkf -w -Lu | jumanpp"]

text2jumanData :: T.Text -> S.Sh([JumanData])
text2jumanData text = do
  jumanLines <- text2jumanLine text
  return $ map jumanParser $ filter (/= T.empty) $ T.lines jumanLines

file2jumanData :: FilePath -> S.Sh([JumanData])
file2jumanData filepath = do
  jumanLines <- file2jumanLine filepath
  return $ map jumanParser $ filter (/= T.empty) $ T.lines jumanLines

text2jumanData' :: T.Text -> IO([JumanData])
text2jumanData' = S.shelly . text2jumanData

file2jumanData' :: FilePath -> S.Sh([JumanData])
file2jumanData' = S.shelly . file2jumanData

-- | Juman分析行のためのデータ形式。
-- | 入力形態素 読み 原型 品詞 品詞ID 品詞細分類 細分類ID 活用型 活用型ID 活用形 活用形ID その他の情報
data JumanData =
  JumanWord T.Text T.Text T.Text T.Text Int T.Text Int T.Text Int T.Text Int T.Text
  | AltWord T.Text T.Text T.Text T.Text Int T.Text Int T.Text Int T.Text Int T.Text
  | EOS
  | Err String T.Text
  deriving (Eq, Show)

printJumanData :: JumanData -> IO()
printJumanData (JumanWord nyuryoku yomi genkei hinsi hinsiID hinsiSaibunrui saibunruiID katuyogata katuyogataID katuyokei katuyokeiID sonota) =
  T.putStrLn $ T.intercalate "#" [
    nyuryoku
    ,yomi
    ,genkei
    ,hinsi
    ,T.pack $ show hinsiID
    ,hinsiSaibunrui
    ,T.pack $ show saibunruiID
    ,katuyogata
    ,T.pack $ show katuyogataID
    ,katuyokei
    ,T.pack $ show katuyokeiID
    ,sonota
    ]
printJumanData (AltWord nyuryoku yomi genkei hinsi hinsiID hinsiSaibunrui saibunruiID katuyogata katuyogataID katuyokei katuyokeiID sonota) =
  printJumanData (JumanWord nyuryoku yomi genkei hinsi hinsiID hinsiSaibunrui saibunruiID katuyogata katuyogataID katuyokei katuyokeiID sonota)
printJumanData EOS = putStrLn "EOS"
printJumanData (Err msg text) = do
  putStr $ "Parse Error: " ++ msg ++ " in "
  T.putStrLn text

-- | Jumanの分析行をパーズし、JumanData形式に変換する。
jumanParser :: T.Text -> JumanData
jumanParser text = 
  case parse (jumanLine <* eof) "" text of
    Left e -> Err (show e) text
    Right t -> t

-- | Juman分析行はEOS、@で始まる行、Jumanの語分析行のいずれか。
jumanLine :: Parser JumanData
jumanLine = eos <|> altWord <|> jumanWord

-- | 半角空白
sep :: Parser ()
sep = do
  _ <- char ' '
  return ()

-- | EOS行
eos :: Parser JumanData
eos = do
  _ <- try (string "EOS")
  return EOS

-- | 空白でない文字
nonSep :: Parser T.Text
nonSep = T.pack <$> (many1 $ noneOf " ")

-- | 行末までの残り（空白を含む）
restOfLine :: Parser T.Text
restOfLine = T.pack <$> many (noneOf "\r\n")

-- | *
asterisk :: Parser T.Text
asterisk = T.singleton <$> char '*'

-- | 数字
number :: Parser Int
number = read <$> (many1 digit)

-- | 入力形態素 読み 原型 品詞 品詞ID 品詞細分類 細分類ID 活用型 活用型ID 活用形 活用形ID その他の情報
-- | その他の情報は無いことがある（KWJA の数詞の行など）。あれば行末までの全部（空白を含む）
jumanWord :: Parser JumanData
jumanWord = do
  nyuryoku <- nonSep
  sep
  yomi <- nonSep
  sep
  genkei <- nonSep
  sep
  hinsi <- nonSep
  sep
  hinsiID <- number
  sep
  hinsiSaibunrui <- nonSep
  sep
  saibunruiID <- number
  sep
  katuyogata <- asterisk <|> nonSep
  sep
  katuyogataID <- number
  sep
  katuyokei <- asterisk <|> nonSep
  sep
  katuyokeiID <- number
  sonota <- option T.empty (sep >> restOfLine) -- absent in some lines (e.g. KWJA's numerals)
  return $ JumanWord nyuryoku yomi genkei hinsi hinsiID hinsiSaibunrui saibunruiID katuyogata katuyogataID katuyokei katuyokeiID sonota

altWord :: Parser JumanData
altWord = do
  _ <- char '@'
  sep
  nyuryoku <- nonSep
  sep
  yomi <- nonSep
  sep
  genkei <- nonSep
  sep
  hinsi <- nonSep
  sep
  hinsiID <- number
  sep
  hinsiSaibunrui <- nonSep
  sep
  saibunruiID <- number
  sep
  katuyogata <- asterisk <|> nonSep
  sep
  katuyogataID <- number
  sep
  katuyokei <- asterisk <|> nonSep
  sep
  katuyokeiID <- number
  sonota <- option T.empty (sep >> restOfLine) -- absent in some lines (e.g. KWJA's numerals)
  return $ AltWord nyuryoku yomi genkei hinsi hinsiID hinsiSaibunrui saibunruiID katuyogata katuyogataID katuyokei katuyokeiID sonota

-- | テキストを受け取り、jumanで語に区切ったのち、動詞・名詞・形容詞・副詞のみ返す。this will be deprecated.
jumanLight :: T.Text -> IO (T.Text, [T.Text])
jumanLight text = do
  jumandata <- S.shelly $ text2jumanData text
  return $ (text, filter (/= T.empty) $ map (\j -> case j of
                                  JumanWord _ _ word pos _ _ _ _ _ _ _ _ | T.isPrefixOf "動詞" pos -> word
                                                                         | T.isPrefixOf "名詞" pos -> word
                                                                         | T.isPrefixOf "形容詞" pos -> word
                                                                         | T.isPrefixOf "副詞" pos -> word
                                                                         | otherwise -> T.empty
                                  AltWord _ _ _ _ _ _ _ _ _ _ _ _ -> T.empty
                                  EOS -> T.empty
                                  Err _ _ -> T.empty
                                  ) jumandata)


