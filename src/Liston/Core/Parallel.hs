-- | Bounded parallel map over IO work, preserving order.
module Liston.Core.Parallel (parallelMap) where

import Control.Concurrent (forkFinally)
import Control.Concurrent.MVar
import Control.Exception (throwIO)
import Control.Monad (forM, forM_, replicateM_)

parallelMap :: Int -> (a -> IO b) -> [a] -> IO [b]
parallelMap workers work items
  | workers <= 1 || length items < 2 = mapM work items
  | otherwise = do
      slots <- forM items (\item -> (,) item <$> newEmptyMVar)
      queue <- newMVar slots
      finished <- newEmptyMVar
      let count = min workers (length items)
          loop = do
            next <- modifyMVar queue (\case { [] -> pure ([], Nothing); (x : xs) -> pure (xs, Just x) })
            forM_ next $ \(item, slot) -> work item >>= putMVar slot >> loop
      replicateM_ count (forkFinally loop (putMVar finished))
      outcomes <- forM [1 .. count] (const (takeMVar finished))
      mapM_ (either throwIO pure) outcomes
      mapM (takeMVar . snd) slots
