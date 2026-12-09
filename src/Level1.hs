{-# HLINT ignore readerExample "Use tuple-section" #-}

-- | Обязательный уровень. Чтение программ, обход λ-термов и ввод-вывод.
module Level1 where

import Control.SimpleMonad
import Data.Set (Set)
import Data.Set qualified as Set
import MetaUtils (todo)
import Data.List (delete)
import Data.Maybe (listToMaybe)
import System.Environment (getArgs)


-- 1.1. Как работает bind?
--
-- Откройте экземпляры Monad для Reader, Writer и State в Control.SimpleMonad.
-- В каждом примере определите, какое значение получит x. Проследите по
-- определению (>>=), что происходит с окружением, журналом или состоянием.
--
-- а) Какое окружение получает второй Reader? Предскажите значение
-- readerExample и запишите пару чисел в predictedReader.

readerExample :: (Int, Int)
readerExample = runReader (Reader (+ 1) >>= \x -> Reader (\env -> (x, env))) 4

predictedReader :: (Int, Int)
predictedReader = (5, 4)

-- б) Как получается итоговый журнал? Предскажите значение writerExample
-- и запишите число и строку в predictedWriter.

writerExample :: (Int, String)
writerExample = runWriter (Writer (3, "a") >>= \x -> Writer (x + 1, show x))

predictedWriter :: (Int, String)
predictedWriter = (4, "a3")

-- в) После runState можно написать программу на встроенном языке
-- с одной изменяемой ячейкой памяти.

stateExample :: Int -> (Int, Int)
stateExample = runState do
  x <- get
  put (x + 1)
  y <- get
  put (2 * y)
  pure x

-- В этом синтаксисе записана обычная функция на Haskell типа Int -> (Int, Int).
-- Напишите её в stateByHand без использования Control.SimpleMonad.

stateByHand :: Int -> (Int, Int)
stateByHand x = (x, 2 * x + 2)


-- 1.2. Свободные переменные через Reader.
--
-- Найдите свободные переменные λ-терма через Reader. В окружении
-- хранится множество имён, связанных снаружи. Допишите ветви Var и Lam,
-- используя ask или asks для чтения окружения и local для входа под λ.
-- В терме (λx. x) x правое вхождение x свободно.
-- Решите задачу без функции reader.

data Lam a = Var a | App (Lam a) (Lam a) | Lam a (Lam a)
  deriving (Eq, Show)

freeVarsReader :: Ord a => Lam a -> Set a
freeVarsReader lam = runReader (go lam) Set.empty
  where
    go :: Ord b => Lam b -> Reader (Set b) (Set b)
    go = \case
      Var v -> asks $ \bound ->
        if Set.member v bound then Set.empty else Set.singleton v
      App l r -> (<>) <$> go l <*> go r
      Lam v body -> local (Set.insert v) (go body)


-- 1.3. Свободные переменные через Writer.
--
-- Напишите весь обход того же дерева через Writer. В выходном моноиде
-- накапливается множество свободных имён. Используйте tell и censor;
-- где должна заканчиваться область действия censor для каждого λ?
-- Решите задачу без функции writer.

freeVarsWriter :: Ord a => Lam a -> Set a
freeVarsWriter = execWriter . go
  where
    go :: Ord b => Lam b -> Writer (Set b) ()
    go = \case
      Var v -> tell (Set.singleton v)
      App l r -> go l >> go r
      Lam v body -> censor (Set.delete v) (go body)


-- 1.4. Утилита cat.
--
-- Напишите mainCat. Прочитайте текст из указанного файла или из stdin,
-- если путь не задан. Напечатайте текст в stdout. Без ключа -n сохраните
-- текст в точности, включая отсутствие перевода строки в конце.
-- С ключом -n пронумеруйте все строки с 1, включая пустые. Для каждой
-- напечатайте табуляцию, номер, табуляцию, текст строки и перевод строки.
-- Пустой ввод даёт пустой вывод в обоих режимах.
--
-- Разбор аргументов уже дан. Вынесите нумерацию строк в чистую функцию.
-- Запустить пример можно командой make run ARGS="app/Main.hs -n".

catOptions :: [String] -> (Maybe FilePath, Bool)
catOptions args = (listToMaybe (delete "-n" args), "-n" `elem` args)

numberLines :: String -> String
numberLines input = concatMap format (zip [1 ..] (lines input))
  where
    format (n, line) = "\t" ++ show n ++ "\t" ++ line ++ "\n"

mainCat :: IO ()
mainCat = do
  args <- getArgs
  let (maybePath, numbered) = catOptions args
  content <- case maybePath of
    Nothing -> getContents
    Just path -> readFile path
  if numbered
    then putStr (numberLines content)
    else putStr content
