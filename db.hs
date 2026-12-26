import Data.List
import Data.Map (Map)
import Data.Map qualified as Map

data Value = Varchar String | Number Int | Boolean Bool
  deriving (Show, Eq)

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

data SQLCommand = Create String Schema | Drop String | Insert String [Value] | Select String (Maybe Cond) | Delete String (Maybe Cond)
  deriving (Show, Eq)

emptyDB :: Database
emptyDB = Map.empty

validSchema :: Schema -> Bool
validSchema schema =
  let noDupl = nubBy (\(colA, _) (colB, _) -> colA == colB) schema
   in length schema == length noDupl && not (null schema)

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

valueFits :: Value -> ColumnType -> Bool
valueFits val colType = case val of
  Varchar _ | colType == VarcharT -> True
  Number _ | colType == NumberT -> True
  Boolean _ | colType == BooleanT -> True
  _ -> False

insertTable :: String -> [Value] -> Database -> (Database, String)
insertTable name values db = case Map.lookup name db of
  Just (schema, rows) ->
    if length values == length schema
      then
        if and (zipWith valueFits values (map snd schema))
          then
            let newRow = Map.fromList (zip (map fst schema) values)
                newTable = (schema, rows ++ [newRow])
             in (Map.insert name newTable db, "DONE, values inserted into " ++ name)
          else (db, "FAILED, values don't match with their supposed types")
      else (db, "FAILED, number of values does not match number of columns")
  Nothing -> (db, "FAILED, table with given name is not in database")

applyOperator :: Operator -> Value -> Value -> Bool
applyOperator op a b = case op of
  Equal -> a == b
  NotEqual -> case (a, b) of
    (Varchar x, Varchar y) -> x /= y
    (Number x, Number y) -> x /= y
    (Boolean x, Boolean y) -> x /= y
    _ -> False
  Less -> case (a, b) of
    (Varchar x, Varchar y) -> x < y
    (Number x, Number y) -> x < y
    (Boolean x, Boolean y) -> x < y
    _ -> False
  Greater -> case (a, b) of
    (Varchar x, Varchar y) -> x > y
    (Number x, Number y) -> x > y
    (Boolean x, Boolean y) -> x > y
    _ -> False

evalCondition :: Maybe Cond -> Row -> Bool
evalCondition cond row = case cond of
  Just (Compare name op val) -> case Map.lookup name row of
    Just a -> applyOperator op a val
    Nothing -> False
  Nothing -> True

showValue :: Value -> String
showValue val = case val of
  Varchar x -> x
  Number x -> show x
  Boolean x -> show x

showRow :: Schema -> Row -> String
showRow schema r =
  let colNames = map fst schema
      strings = map (\name -> maybe "NULL" showValue (Map.lookup name r)) colNames
   in intercalate ", " strings

showSelectRes :: [String] -> Schema -> String
showSelectRes result schema =
  let header = intercalate ", " (map fst schema)
      res = intercalate "\n" result
   in header ++ "\n" ++ res

selectTable :: String -> Maybe Cond -> Database -> (Database, String)
selectTable name cond db = case Map.lookup name db of
  Just (schema, rows) ->
    let newRows = filter (evalCondition cond) rows
        result = map (showRow schema) newRows
     in (db, showSelectRes result schema)
  Nothing -> (db, "FAILED, table with given name is not in database")

deleteFrom :: String -> Maybe Cond -> Database -> (Database, String)
deleteFrom name cond db = case Map.lookup name db of
  Just (schema, rows) ->
    let newRows = filter (\row -> not (evalCondition cond row)) rows
        newTable = (schema, newRows)
        numDeleted = show ((length rows) - (length newRows))
     in (Map.insert name newTable db, "DONE, " ++ numDeleted ++ " rows deleted")
  Nothing -> (db, "FAILED, table with given name is not in database")

applyCommand :: SQLCommand -> Database -> (Database, String)
applyCommand cmd db = case cmd of
  Create name schema -> createTable name schema db
  Drop name -> dropTable name db
  Insert name values -> insertTable name values db
  Select name cond -> selectTable name cond db
  Delete name cond -> deleteFrom name cond db