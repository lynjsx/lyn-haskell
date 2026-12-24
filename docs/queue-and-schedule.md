# Jobs and times

```haskell
-- ui/pages/index.lynh
-- @Job "report"
makeReport :: Text -> Server ()
makeReport month = do
  Queue.progress 50 "counting"
  Env.logValue ("Report for " <> month)

-- @Rpc
-- @Public
order :: Text -> Server Int
order month = Queue.push "report" month

-- @Rpc
-- @Public
stateOf :: Int -> Server Text
stateOf job = maybe "unknown" (.status) <$> Queue.get job

-- @Schedule "30 8 * * 1-5"
everyMorning :: Server ()
everyMorning = Env.logValue ("good morning" :: Text)

index :: Component
index = do
  job <- state 0
  return <button onClick={job =: order "May"}>Order {job}</button>
```

- `Queue.push name value` puts a job into the database and gives its number. The function with `-- @Job "name"` gets the value. It is done after the request, by the server itself or by `lynh queue:work`.
- A job that fails is tried again, three times in all. It can run twice if the server stops in the middle: write it so that this does no harm.
- `Queue.get id` has `status` (`pending`, `running`, `completed`, `dead`), `percent`, `note` and `error`.
- `Queue.pushOnce key name value` doesn't add one while another with this key waits, `Queue.pushIn seconds name value` waits, and `Queue.pushFor userId name value` is for one account: only it, and an admin, may ask for its state.
- `-- @Schedule "30 8 * * 1-5"`: minute, hour, day, month, day of the week, in the time zone of the server. Here: half past eight, Monday to Friday. `lynh schedule:run NAME` runs one now.
- `LYN_JOBS=off` switches both off in the server, for when `lynh queue:work` runs apart. In a built app that is `./app queue:work`.

`lynh queue:stats` counts the jobs, `lynh schedule:list` shows the times. Jobs need a database in a file.
