data ByteString = BS
		{-# UNPACK #-}	!(ForeignPtr Word8) -- payload
        {-# UNPACK #-} !Int                -- length                  
    deriving (Typeable)