# Uploads and files

```haskell
-- ui/pages/index.lynh
data Stored = Stored { address, kind :: Text }

-- @Route POST "/photos"
-- @RateLimit 20 60
photos :: Server Stored
photos = do
  came <- Http.files
  file <- maybe (fail' 422 "Choose a file.") pure (listToMaybe came)
  when (file.size > 2000000) $ fail' 413 "At most 2 MB, please."
  name <- ("photos/" <>) <$> Crypto.randomHex 16
  ok <- Storage.putUpload name file
  unless ok $ fail' 422 "This kind of file can't be stored."
  address <- Storage.url name 3600
  pure (Stored address file.mime)

index :: Component
index = return
  <form method="post" action="/photos" enctype="multipart/form-data">
    <input type="file" name="photo" />
    <button>Upload</button>
  </form>
```

A file of `Http.files` has `field`, `filename`, `mime` and `size`. The name comes from the visitor, so make your own, as here. The type is found by looking into the file, not believed. Your code never holds the content: `Storage.putUpload` puts it away, and gives `False` for files that a browser would run, such as HTML and SVG.

To stay on the page, use `onSubmit={\e -> answer <~ upload "/photos" e}`: it sends the form's files and gives the text of the answer.

| | |
|---|---|
| `Storage.put "notes/1.txt" text` | stores a text |
| `Storage.get "notes/1.txt"` | the text, or `Nothing` |
| `Storage.delete "notes/1.txt"` | |
| `Storage.url "notes/1.txt" 3600` | an address that opens the file for an hour, for everybody who has it |

The files are in `storage/`, which only the user of the server can read. Nothing there can be opened without an address from `Storage.url`. Names with `..`, hidden files and names from the root are refused.
