import Data.List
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

data SQLCommand = Create String Schema | Drop String
  deriving (Show, Eq)

emptyDB :: Database
emptyDB = Map.empty

validSchema :: Schema -> Bool
validSchema sc =
  let noDupl = nubBy (\(colA, _) (colB, _) -> colA == colB) sc
   in length sc == length noDupl

createTable :: String -> Schema -> Database -> (Database, String)
createTable name schema db =
  if Map.member name db
    then (db, "FAILED, table with given name already exists")
    else
      if validSchema schema
        then
      let table = (schema, [])
       in (Map.insert name table db, "DONE, new table " ++ name ++ " created")
        else (db, "FAILED, given schema is not valid")

dropTable :: String -> Database -> (Database, String)
dropTable name db =
  if Map.member name db
    then (Map.delete name db, "DONE, table " ++ name ++ " dropped")
    else (db, "FAILED, table with given name is not in database")

applyCommand :: SQLCommand -> Database -> (Database, String)
applyCommand cmd db = case cmd of
  Create name schema -> createTable name schema db
  Drop name -> dropTable name db
