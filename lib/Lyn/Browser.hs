-- | What a handler can do in the browser, besides changing state and calling server functions. Each of these is written
-- in JavaScript in runtime/dist/haskell.js under the same name.
module Lyn.Browser
  ( targetValue, targetChecked, targetScroll, targetFiles, eventKey, preventDefault, stopPropagation, setDragData, dragData
  , navigate, reload, alert, confirm, prompt, delay, logText, focusOn, copyText, storageGet, storageSet, currentPath, nowMillis
  , attempt, resetForm, formValue, upload
  ) where

import Data.Text (Text)
import Lyn.Html

onlyThere :: a
onlyThere = error "this is for handlers, which run in the browser"

-- | The text of the field that changed
targetValue :: Event -> Text
targetValue _ = onlyThere
targetChecked :: Event -> Bool
targetChecked _ = onlyThere
-- | How far down a part with a scroll bar is, in pixels
targetScroll :: Event -> Int
targetScroll _ = onlyThere
-- | The names of the files that were chosen
targetFiles :: Event -> [Text]
targetFiles _ = onlyThere
-- | The key that was pressed: "Enter", "a"
eventKey :: Event -> Text
eventKey _ = onlyThere
preventDefault, stopPropagation, resetForm :: Event -> Handler ()
preventDefault _ = onlyThere
stopPropagation _ = onlyThere
resetForm _ = onlyThere
-- | A field of the form that is sent, by its name
formValue :: Text -> Event -> Text
formValue _ _ = onlyThere
setDragData :: Text -> Event -> Handler ()
setDragData _ _ = onlyThere
dragData :: Event -> Text
dragData _ = onlyThere
navigate, alert, logText, focusOn, copyText :: Text -> Handler ()
navigate _ = onlyThere
alert _ = onlyThere
logText _ = onlyThere
focusOn _ = onlyThere
copyText _ = onlyThere
reload :: Handler ()
reload = onlyThere
confirm :: Text -> Handler Bool
confirm _ = onlyThere
prompt :: Text -> Text -> Handler (Maybe Text)
prompt _ _ = onlyThere
-- | Waits so many milliseconds
delay :: Int -> Handler ()
delay _ = onlyThere
storageGet :: Text -> Handler (Maybe Text)
storageGet _ = onlyThere
storageSet :: Text -> Text -> Handler ()
storageSet _ _ = onlyThere
currentPath :: Handler Text
currentPath = onlyThere
nowMillis :: Handler Int
nowMillis = onlyThere
-- | What went wrong, as a text for people, or the value
attempt :: Handler a -> Handler (Either Text a)
attempt _ = onlyThere
-- | Sends the files that were chosen in this form to an address, and gives the answer's text
upload :: Text -> Event -> Handler Text
upload _ _ = onlyThere
