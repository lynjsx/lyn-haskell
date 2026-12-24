# Mail

```haskell
-- ui/pages/index.lynh
-- @Rpc
-- @Public
-- @RateLimit 3 600
contact :: Text -> Text -> Server Bool
contact from text = do
  when (T.null (T.strip text)) $ fail' 422 "Write something first."
  Mail.send "shop@example.com" ("Question from " <> T.strip from) text

index :: Component
index = do
  text <- state ""
  sent <- state False
  return
    <form onSubmit={sent =: contact "the website" text}>
      <textarea name="text" value={text} onInput={\e -> text =: targetValue e} />
      <button>Send</button>
      {if sent then <p>Thank you.</p> else mempty}
    </form>
```

`Mail.send to subject text` gives `False` when the mail couldn't be handed over, or when a line break is in the address or subject.

| `MAIL_DRIVER` | |
|---|---|
| `log` | written into `.lyn-cache/mail.log`. This is what happens while developing |
| `smtp` | to the mail server `SMTP_HOST` and `SMTP_PORT`, from `MAIL_FROM` |
| `none` | nowhere |

**The connection to the mail server isn't encrypted, and Lyn doesn't sign in there.** Use a mail server on the same computer, such as Postfix, that hands the mails on. HTML and attachments aren't there either.

A mail takes time. Send it from a [job](queue-and-schedule.md), so that the visitor doesn't wait.
