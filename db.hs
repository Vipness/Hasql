import Data.Map (Map)
import Data.Map qualified as Map

data Value = Varchar String | Number Int | Boolean Bool
  deriving (Show, Eq, Ord)

type Row = Map String Value

data ColumnType = VarcharT | NumberT | BooleanT
  deriving (Show, Eq)

type Schema = [(String, ColumnType)]

type Table = (Schema, [Row])

type Database = Map String Table

data Operator = Equal | NotEqual | Less | Greater
  deriving (Show, Eq)

data Cond = Compare String Operator Value
  deriving (Show, Eq)
data SQLCommand = Create String Schema -- \| Drop String | Insert String

db :: Database
db = Map.empty

createTable :: SQLCommand -> Database -> (Database, String)
createTable cmd db = case cmd of
  Create name schema ->
    if Map.member name db
      then (db, "FAILED, table with given name already exists")
      else
        let row = Map.empty
            table = (schema, [Map.empty])
         in (Map.insert name table db, "DONE, new table " ++ name ++ " created")
