module TodoList where

data Priority = Low | Medium | High
data Task = Task String Priority Bool

taskName (Task name _ _) = name
priority (Task _ value _) = value
isDone (Task _ _ done) = done

markDone wanted tasks = case tasks of
  [] -> []
  Task name level done:rest ->
    Task name level (done || name == wanted) : markDone wanted rest

pendingCount tasks = case tasks of
  [] -> 0
  task:rest -> (if isDone task then 0 else 1) + pendingCount rest

highPriorityPending tasks = case tasks of
  [] -> 0
  Task _ High done : rest -> (if done then 0 else 1) + highPriorityPending rest
  _:rest -> highPriorityPending rest

data NextTask = NoTasks | NextTask String

nextTask tasks = case tasks of
  [] -> NoTasks
  task:rest -> if isDone task then nextTask rest else NextTask (taskName task)

nextName tasks = case nextTask tasks of
  NoTasks -> "nothing to do"
  NextTask name -> name

tasks0 =
  [ Task "Write project update" High False
  , Task "Buy groceries" Medium False
  , Task "Book train ticket" High False
  , Task "Water plants" Low True
  ]

tasks = markDone "Buy groceries" tasks0

main = do
  putStrLn ("Pending tasks: " ++ show (pendingCount tasks))
  putStrLn ("Urgent tasks: " ++ show (highPriorityPending tasks))
  putStrLn ("Next task: " ++ nextName tasks)
  putStrLn ("After finishing the update: "
    ++ nextName (markDone "Write project update" tasks))
  putStrLn ("Completed tasks: " ++ show (length tasks - pendingCount tasks))
