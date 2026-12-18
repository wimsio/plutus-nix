mkTermToEvaluate :: (MonadError EvaluationError m) => SerializedScript -> [PLC.Data] -> m (UPLC.Term UPLC.NamedDeBruijn PLC.DefaultUni PLC.DefaultFun ())
mkTermToEvaluate bs args = do
    s@(Script (UPLC.Program _ v _)) <- liftEither $ first CodecError $ CBOR.deserialiseOrFail $ fromStrict $ fromShort bs
    unless (v == PLC.defaultVersion ()) $ throwError $ IncompatibleVersionError v
    let appliedScript = unScript $ Scripts.applyArguments s args
        -- add fake names to keep the api working on NamedDeBruijn
        namedT = UPLC.termMapNames UPLC.fakeNameDeBruijn $ UPLC._progTerm appliedScript
    -- make sure that term is closed, i.e. well-scoped
    liftEither $ first DeBruijnError $ UPLC.checkScope namedT
    pure namedT