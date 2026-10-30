{-# LANGUAGE ForeignFunctionInterface #-}

module Answer where

foreign export ccall "answer" answer :: Int

answer :: Int
answer = 42
