{-# LANGUAGE OverloadedStrings #-}

import Web.Scotty
import Database.MySQL.Simple
import Control.Monad.IO.Class (liftIO)
import qualified Data.Text as T
import qualified Data.Text.Lazy as L
import Data.Text.Lazy (Text)

-- DB接続情報はそのまま
connInfo :: ConnectInfo
connInfo = defaultConnectInfo {
             connectHost     = "127.0.0.1",
             connectUser     = "cocozip",
             connectPassword = "BB4-QerHVORyNIzr",
             connectDatabase = "zipcode_db"
           }

formatZip :: T.Text -> L.Text
formatZip z = 
    let s = T.unpack z
    in if length s == 7 then L.pack $ "〒" ++ take 3 s ++ "-" ++ drop 3 s else L.fromStrict z

layout :: Text -> Text -> Text
layout pageTitle content = mconcat
    [ "<!DOCTYPE html><html><head><meta charset='utf-8'><title>", pageTitle, "</title>"
    , "<link rel='icon' href='https://blog.haskell.org/images/haskell-opengraph.png' type='image/png'>"
    , "<style>"
    , "body { margin: 0; font-family: sans-serif; background-color: #f0f2f5; }"
    , ".header { background-color: #1a1a1a; color: white; padding: 0 20px; display: flex; align-items: center; justify-content: space-between; height: 65px; }"
    , ".title { font-size: 2.25rem; font-weight: bold; }"
    , ".site-name { font-size: 2rem; color: #ccc; }"
    , ".container { padding: 40px; max-width: 1000px; margin: 0 auto; }"
    , ".search-row { display: flex; gap: 20px; margin-bottom: 20px; }"
    , ".card { background: white; padding: 25px; border-radius: 8px; box-shadow: 0 4px 6px rgba(0,0,0,0.1); flex: 1; }"
    , ".btn-box { display: flex; gap: 8px; justify-content: flex-end; }"
    , ".action-btn { display: inline-flex; align-items: center; gap: 6px; padding: 8px 14px; border-radius: 6px; text-decoration: none; font-size: 13px; font-weight: bold; cursor: pointer; color: white; border: none; }"
    , ".maps-btn { background-color: #ea4335; }"
    , ".ai-btn { background-color: #10a37f; }"
    , "input[type='text'] { width: 100%; box-sizing: border-box; padding: 12px; border: 1px solid #ddd; border-radius: 4px; }"
    , "button.search-btn { width: 100%; padding: 12px; background-color: #5e5086; color: white; border: none; border-radius: 4px; cursor: pointer; margin-top: 10px; }"
    , "table { width: 100%; border-collapse: collapse; margin-top: 20px; width: 100%; }"
    , "td { border-bottom: 1px solid #eee; padding: 12px; vertical-align: middle; }"
    , "       .nav-btn {"
    , "            display: inline-flex;"
    , "            align-items: center;"
    , "            padding: 6px 16px;"
    , "            margin-right: 12px;"
    , "            border-radius: 20px;"
    , "            text-decoration: none;"
    , "            font-size: 13px;"
    , "            font-weight: bold;"
    , "            color: white;"
    , "            border: 1px solid rgba(255, 255, 255, 0.4);"
    , "            background-color: rgba(255, 255, 255, 0.1);"
    , "            transition: all 0.2s ease;"
    , "        }"
    , "        .nav-btn:hover {"
    , "            background-color: white;"
    , "            color: #007d9c;"
    , "            transform: translateY(-1px);"
    , "    }"
    , "</style>"
    , "<script>"
    , "function openMap(addr) { window.open('https://www.google.com/maps/search/' + encodeURIComponent(addr), '_blank'); }"
    , "function openAI(addr) { window.open('https://chatgpt.com/?q=' + encodeURIComponent(addr + ' について詳しく教えて'), '_blank'); }"
    , "</script>"
    , "</head><body>"
    , "<div class='header'>"
    , "  <div style='display:flex; align-items:center;'><img src='https://www.haskell.org/img/haskell-logo.svg' style='height:35px;margin-right:15px;'><span class='title'>Haskell DB サービス</span></div>"
    , "  <div style='display:flex; align-items:center;'>"
    , "    <a href='https://ja.wikipedia.org/wiki/Haskell' target='_blank' class='nav-btn'>Info</a>"
    , "    <a href='/docs/readme.html' class='nav-btn'>ReadMe</a>"
    , "    <img src='https://sv1.etech21.net/assets/eTech21.png' style='height:35px;margin-right:10px;' alt='e-Tech21 Logo'>"
    , "    <span class='site-name'>e-Tech21.net</span>"
    , "  </div>"
    , "</div>"
    , "<div class='container'>" <> content <> "</div>"
    , "</body></html>"
    ]

main :: IO ()
main = scotty 8080 $ do
    get "/" $ do
        ps <- queryParams
        let qZip = maybe "" id (lookup "q" ps)
        let qAddr = maybe "" id (lookup "addr" ps)
        rows <- liftIO $ do
            conn <- connect connInfo
            res <- if not (T.null qZip)
                   then query conn "SELECT zipcode, prefectures, city, town, town_kana FROM zipcode WHERE zipcode LIKE ? LIMIT 100" (Only $ T.unpack qZip ++ "%")
                   else if not (T.null qAddr)
                   then query conn "SELECT zipcode, prefectures, city, town, town_kana FROM zipcode WHERE CONCAT(prefectures, city, town) LIKE ? LIMIT 100" (Only $ "%" ++ T.unpack qAddr ++ "%")
                   else return []
            close conn
            return (res :: [(T.Text, T.Text, T.Text, T.Text, T.Text)])

        let tableRows = mconcat [ 
                let addr = p <> c <> t
                in "<tr><td><span style='font-family:monospace; font-weight:bold; color:#5e5086;'>" <> formatZip z <> "</span></td>"
                <> "<td><span style='font-size:1.1rem;'>" <> L.fromStrict addr <> "</span></td>"
                <> "<td><div class='btn-box'>"
                -- Google Mapsボタン
                <> "<button onclick=\"openMap('" <> L.fromStrict addr <> "')\" class='action-btn maps-btn'>MAP</button>"
                -- ChatGPTボタン
                <> "<button onclick=\"openAI('" <> L.fromStrict addr <> "')\" class='action-btn ai-btn'>AI</button>"
                <> "</div></td></tr>" 
              | (z, p, c, t, tk) <- rows ]

        html $ layout "住所検索" $ mconcat
            [ "<div class='search-row'>"
            , "<div class='card'><h2>住所検索</h2><form action='/' method='GET'><input type='text' name='addr' placeholder='新宿区歌舞伎町' value='" <> L.fromStrict qAddr <> "'><button type='submit' class='search-btn'>住所から調べる</button></form></div>"
            , "<div class='card'><h2>郵便番号検索</h2><form action='/' method='GET'><input type='text' name='q' placeholder='1600021' maxlength='7' value='" <> L.fromStrict qZip <> "'><button type='submit' class='search-btn'>番号から調べる</button></form></div>"
            , "</div>"
            , if null rows && (not (T.null qZip) || not (T.null qAddr)) then "<div class='card'>該当なし</div>" else if null rows then "" else "<div class='card'><h2>検索結果</h2><table>" <> tableRows <> "</table></div>"
            ]
