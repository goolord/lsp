{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ViewPatterns #-}

{- |
Handles the "Language.LSP.Types.TextDocumentDidChange" \/
"Language.LSP.Types.TextDocumentDidOpen" \/
"Language.LSP.Types.TextDocumentDidClose" messages to keep an in-memory
`filesystem` of the current client workspace.  The server can access and edit
files in the client workspace by operating on the "VFS" in "LspFuncs".
-}
module Language.LSP.VFS (
  VFS (..),
  vfsMap,
  VirtualFile (..),
  ClosedVirtualFile (..),
  VirtualFileEntry (..),
  lsp_version,
  file_version,
  file_text,
  language_id,
  _Open,
  _Closed,
  virtualFileText,
  virtualFileVersion,
  virtualFileLanguageKind,
  closedVirtualFileLanguageKind,
  virtualFileEntryLanguageKind,
  VfsLog (..),

  -- * Managing the VFS
  emptyVFS,
  openVFS,
  changeFromClientVFS,
  changeFromServerVFS,
  persistFileVFS,
  closeVFS,

  -- * Positions and transformations
  CodePointPosition (..),
  line,
  character,
  codePointPositionToPosition,
  positionToCodePointPosition,
  CodePointRange (..),
  start,
  end,
  codePointRangeToRange,
  rangeToCodePointRange,

  -- * manipulating the file contents
  rangeLinesFromVfs,

  -- * for tests
  applyChanges,
  applyChange,
  changeChars,
) where

import Colog.Core (LogAction (..), Severity (..), WithSeverity (..), (<&))
import Control.Lens hiding (parts, (<.>))
import Control.Monad
import Control.Monad.State
import Data.Foldable (traverse_)
import Data.Hashable
import Data.Int (Int32)
import Data.List
import Data.Map.Strict qualified as Map
import Data.Ord
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.NanoRope (Rope, Unit (..))
import Data.Text.NanoRope qualified as Rope
import Language.LSP.Protocol.Lens qualified as J
import Language.LSP.Protocol.Message qualified as J
import Language.LSP.Protocol.Types qualified as J
import Prettyprinter hiding (line)
import System.Directory
import System.FilePath

-- ---------------------------------------------------------------------
{-# ANN module ("hlint: ignore Eta reduce" :: String) #-}
{-# ANN module ("hlint: ignore Redundant do" :: String) #-}

-- ---------------------------------------------------------------------

data VirtualFile = VirtualFile
  { _lsp_version :: !Int32
  -- ^ The LSP version of the document
  , _file_version :: !Int
  -- ^ This number is only incremented whilst the file
  -- remains in the map.
  , _file_text :: !Rope
  -- ^ The full contents of the document
  , _language_id :: !(Maybe J.LanguageKind)
  -- ^ The text document's language identifier
  -- This is a Maybe, since when we use the VFS as a client
  -- we don't have this information, since server sends WorkspaceEdit
  -- notifications without a language kind.
  -- When using the VFS in a server, this should always be Just.
  }
  deriving (Show)

{- | Represents a closed file in the VFS
We are keeping track of this in order to be able to get information
on virtual files after they were closed.
-}
data ClosedVirtualFile = ClosedVirtualFile
  { _language_id :: !(Maybe J.LanguageKind)
  -- ^ see 'VirtualFile._language_id'
  }
  deriving (Show)

data VirtualFileEntry = Open VirtualFile | Closed ClosedVirtualFile
  deriving (Show)

data VFS = VFS
  { _vfsMap :: !(Map.Map J.NormalizedUri VirtualFileEntry)
  }
  deriving (Show)

data VfsLog
  = SplitInsideCodePoint Rope.Position Rope
  | ApplyChangeToClosedFile J.NormalizedUri
  | URINotFound J.NormalizedUri
  | Opening J.NormalizedUri
  | Closing J.NormalizedUri
  | PersistingFile J.NormalizedUri FilePath
  | CantRecursiveDelete J.NormalizedUri
  | DeleteNonExistent J.NormalizedUri
  deriving (Show)

instance Pretty VfsLog where
  pretty (SplitInsideCodePoint pos r) =
    "VFS: asked to make change inside code point. Position" <+> viaShow pos <+> "in" <+> viaShow r
  pretty (ApplyChangeToClosedFile uri) = "VFS: trying to apply a change to a closed file" <+> pretty uri
  pretty (URINotFound uri) = "VFS: don't know about URI" <+> pretty uri
  pretty (Opening uri) = "VFS: opening" <+> pretty uri
  pretty (Closing uri) = "VFS: closing" <+> pretty uri
  pretty (PersistingFile uri fp) = "VFS: Writing virtual file for" <+> pretty uri <+> "to" <+> viaShow fp
  pretty (CantRecursiveDelete uri) =
    "VFS: can't recursively delete" <+> pretty uri <+> "because we don't track directory status"
  pretty (DeleteNonExistent uri) = "VFS: asked to delete non-existent file" <+> pretty uri

makeFieldsNoPrefix ''VirtualFile
makeFieldsNoPrefix ''ClosedVirtualFile
makeFieldsNoPrefix ''VFS
makePrisms ''VirtualFileEntry

---

virtualFileText :: VirtualFile -> Text
virtualFileText vf = Rope.toText (_file_text vf)

virtualFileVersion :: VirtualFile -> Int32
virtualFileVersion vf = _lsp_version vf

virtualFileLanguageKind :: VirtualFile -> Maybe J.LanguageKind
virtualFileLanguageKind vf = vf ^. language_id

closedVirtualFileLanguageKind :: ClosedVirtualFile -> Maybe J.LanguageKind
closedVirtualFileLanguageKind vf = vf ^. language_id

virtualFileEntryLanguageKind :: VirtualFileEntry -> Maybe J.LanguageKind
virtualFileEntryLanguageKind (Open vf) = virtualFileLanguageKind vf
virtualFileEntryLanguageKind (Closed vf) = closedVirtualFileLanguageKind vf

toClosedVirtualFile :: VirtualFile -> ClosedVirtualFile
toClosedVirtualFile vf =
  ClosedVirtualFile
    { _language_id = virtualFileLanguageKind vf
    }

---

emptyVFS :: VFS
emptyVFS = VFS mempty

-- ---------------------------------------------------------------------

-- | Applies the changes from a 'J.DidOpenTextDocument' to the 'VFS'
openVFS :: (MonadState VFS m) => LogAction m (WithSeverity VfsLog) -> J.TMessage 'J.Method_TextDocumentDidOpen -> m ()
openVFS logger msg = do
  let J.TextDocumentItem (J.toNormalizedUri -> uri) languageId version text = msg ^. J.params . J.textDocument
      vfile = VirtualFile version 0 (Rope.fromText text) (Just languageId)
  logger <& Opening uri `WithSeverity` Debug
  vfsMap . at uri .= (Just $ Open vfile)

-- ---------------------------------------------------------------------

-- | Applies a 'DidChangeTextDocumentNotification' to the 'VFS'
changeFromClientVFS :: (MonadState VFS m) => LogAction m (WithSeverity VfsLog) -> J.TMessage 'J.Method_TextDocumentDidChange -> m ()
changeFromClientVFS logger msg = do
  let
    J.DidChangeTextDocumentParams vid changes = msg ^. J.params
    -- the client shouldn't be sending over a null version, only the server, but we just use 0 if that happens
    J.VersionedTextDocumentIdentifier (J.toNormalizedUri -> uri) version = vid
  vfs <- get
  case vfs ^. vfsMap . at uri of
    Just (Open (VirtualFile _ file_ver contents kind)) -> do
      contents' <- applyChanges logger contents changes
      vfsMap . at uri .= Just (Open (VirtualFile version (file_ver + 1) contents' kind))
    Just (Closed (ClosedVirtualFile _)) -> logger <& ApplyChangeToClosedFile uri `WithSeverity` Warning
    Nothing -> logger <& URINotFound uri `WithSeverity` Warning

-- ---------------------------------------------------------------------

applyCreateFile :: (MonadState VFS m) => J.CreateFile -> m ()
applyCreateFile (J.CreateFile _ann _kind (J.toNormalizedUri -> uri) options) =
  vfsMap
    %= Map.insertWith
      (\new old -> if shouldOverwrite then new else old)
      uri
      (Open (VirtualFile 0 0 mempty Nothing))
 where
  shouldOverwrite :: Bool
  shouldOverwrite = case options of
    Nothing -> False -- default
    Just (J.CreateFileOptions Nothing Nothing) -> False -- default
    Just (J.CreateFileOptions Nothing (Just True)) -> False -- `ignoreIfExists` is True
    Just (J.CreateFileOptions Nothing (Just False)) -> True -- `ignoreIfExists` is False
    Just (J.CreateFileOptions (Just True) Nothing) -> True -- `overwrite` is True
    Just (J.CreateFileOptions (Just True) (Just True)) -> True -- `overwrite` wins over `ignoreIfExists`
    Just (J.CreateFileOptions (Just True) (Just False)) -> True -- `overwrite` is True
    Just (J.CreateFileOptions (Just False) Nothing) -> False -- `overwrite` is False
    Just (J.CreateFileOptions (Just False) (Just True)) -> False -- `overwrite` is False
    Just (J.CreateFileOptions (Just False) (Just False)) -> False -- `overwrite` wins over `ignoreIfExists`

applyRenameFile :: (MonadState VFS m) => J.RenameFile -> m ()
applyRenameFile (J.RenameFile _ann _kind (J.toNormalizedUri -> oldUri) (J.toNormalizedUri -> newUri) options) = do
  vfs <- get
  case vfs ^. vfsMap . at oldUri of
    -- nothing to rename
    Nothing -> pure ()
    Just file -> case vfs ^. vfsMap . at newUri of
      -- the target does not exist, just move over
      Nothing -> do
        vfsMap . at oldUri .= Nothing
        vfsMap . at newUri .= Just file
      Just _ -> when shouldOverwrite $ do
        vfsMap . at oldUri .= Nothing
        vfsMap . at newUri .= Just file
 where
  shouldOverwrite :: Bool
  shouldOverwrite = case options of
    Nothing -> False -- default
    Just (J.RenameFileOptions Nothing Nothing) -> False -- default
    Just (J.RenameFileOptions Nothing (Just True)) -> False -- `ignoreIfExists` is True
    Just (J.RenameFileOptions Nothing (Just False)) -> True -- `ignoreIfExists` is False
    Just (J.RenameFileOptions (Just True) Nothing) -> True -- `overwrite` is True
    Just (J.RenameFileOptions (Just True) (Just True)) -> True -- `overwrite` wins over `ignoreIfExists`
    Just (J.RenameFileOptions (Just True) (Just False)) -> True -- `overwrite` is True
    Just (J.RenameFileOptions (Just False) Nothing) -> False -- `overwrite` is False
    Just (J.RenameFileOptions (Just False) (Just True)) -> False -- `overwrite` is False
    Just (J.RenameFileOptions (Just False) (Just False)) -> False -- `overwrite` wins over `ignoreIfExists`

applyDeleteFile :: (MonadState VFS m) => LogAction m (WithSeverity VfsLog) -> J.DeleteFile -> m ()
applyDeleteFile logger (J.DeleteFile _ann _kind (J.toNormalizedUri -> uri) options) = do
  -- NOTE: we are ignoring the `recursive` option here because we don't know which file is a directory
  when (options ^? _Just . J.recursive . _Just == Just True) $
    logger <& CantRecursiveDelete uri `WithSeverity` Warning
  -- Remove and get the old value so we can check if it was missing
  old <- vfsMap . at uri <.= Nothing
  case old of
    -- It's not entirely clear what the semantics of 'ignoreIfNotExists' are, but if it
    -- doesn't exist and we're not ignoring it, let's at least log it.
    Nothing
      | options ^? _Just . J.ignoreIfNotExists . _Just /= Just True ->
          logger <& CantRecursiveDelete uri `WithSeverity` Warning
    _ -> pure ()

applyTextDocumentEdit :: (MonadState VFS m) => LogAction m (WithSeverity VfsLog) -> J.TextDocumentEdit -> m ()
applyTextDocumentEdit logger (J.TextDocumentEdit vid edits) = do
  -- all edits are supposed to be applied at once
  -- so apply from bottom up so they don't affect others
  let sortedEdits = sortOn (Down . editRange) edits
      changeEvents = map editToChangeEvent sortedEdits
      -- TODO: is this right?
      vid' = J.VersionedTextDocumentIdentifier (vid ^. J.uri) (case vid ^. J.version of J.InL v -> v; J.InR _ -> 0)
      ps = J.DidChangeTextDocumentParams vid' changeEvents
      notif = J.TNotificationMessage "" J.SMethod_TextDocumentDidChange ps
  changeFromClientVFS logger notif
 where
  editRange :: J.TextEdit J.|? J.AnnotatedTextEdit -> J.Range
  editRange (J.InR e) = e ^. J.range
  editRange (J.InL e) = e ^. J.range

  editToChangeEvent :: J.TextEdit J.|? J.AnnotatedTextEdit -> J.TextDocumentContentChangeEvent
  editToChangeEvent (J.InR e) = J.TextDocumentContentChangeEvent $ J.InL $ J.TextDocumentContentChangePartial{_range = e ^. J.range, _rangeLength = Nothing, _text = e ^. J.newText}
  editToChangeEvent (J.InL e) = J.TextDocumentContentChangeEvent $ J.InL $ J.TextDocumentContentChangePartial{_range = e ^. J.range, _rangeLength = Nothing, _text = e ^. J.newText}

applyDocumentChange :: (MonadState VFS m) => LogAction m (WithSeverity VfsLog) -> J.DocumentChange -> m ()
applyDocumentChange logger (J.InL change) = applyTextDocumentEdit logger change
applyDocumentChange _ (J.InR (J.InL change)) = applyCreateFile change
applyDocumentChange _ (J.InR (J.InR (J.InL change))) = applyRenameFile change
applyDocumentChange logger (J.InR (J.InR (J.InR change))) = applyDeleteFile logger change

-- | Applies the changes from a 'ApplyWorkspaceEditRequest' to the 'VFS'
changeFromServerVFS :: forall m. MonadState VFS m => LogAction m (WithSeverity VfsLog) -> J.TMessage 'J.Method_WorkspaceApplyEdit -> m ()
changeFromServerVFS logger msg = do
  let J.ApplyWorkspaceEditParams _label edit = msg ^. J.params
      J.WorkspaceEdit mChanges mDocChanges _anns = edit
  case mDocChanges of
    Just docChanges -> applyDocumentChanges docChanges
    Nothing -> case mChanges of
      Just cs -> applyDocumentChanges $ map J.InL $ Map.foldlWithKey' changeToTextDocumentEdit [] cs
      Nothing -> pure ()
 where
  changeToTextDocumentEdit acc uri edits =
    acc ++ [J.TextDocumentEdit (J.OptionalVersionedTextDocumentIdentifier uri (J.InL 0)) (fmap J.InL edits)]

  applyDocumentChanges :: [J.DocumentChange] -> m ()
  applyDocumentChanges = traverse_ (applyDocumentChange logger) . sortOn project

  -- for sorting [DocumentChange]
  project :: J.DocumentChange -> Maybe J.Int32
  project (J.InL textDocumentEdit) = case textDocumentEdit ^. J.textDocument . J.version of
    J.InL v -> Just v
    _ -> Nothing
  project _ = Nothing

-- ---------------------------------------------------------------------
virtualFileName :: FilePath -> J.NormalizedUri -> VirtualFile -> FilePath
virtualFileName prefix uri (VirtualFile _ file_ver _ _) =
  let uri_raw = J.fromNormalizedUri uri
      basename = maybe "" takeFileName (J.uriToFilePath uri_raw)
      -- Given a length and a version number, pad the version number to
      -- the given n. Does nothing if the version number string is longer
      -- than the given length.
      padLeft :: Int -> Int -> String
      padLeft n num =
        let numString = show num
         in replicate (n - length numString) '0' ++ numString
   in prefix </> basename ++ "-" ++ padLeft 5 file_ver ++ "-" ++ show (hash uri_raw) <.> takeExtensions basename

-- | Write a virtual file to a file in the given directory if it exists in the VFS.
persistFileVFS :: (MonadIO m) => LogAction m (WithSeverity VfsLog) -> FilePath -> VFS -> J.NormalizedUri -> Maybe (FilePath, m ())
persistFileVFS logger dir vfs uri =
  case vfs ^. vfsMap . at uri of
    Nothing -> Nothing
    (Just (Closed _)) -> Nothing
    (Just (Open vf)) ->
      let tfn = virtualFileName dir uri vf
          action = do
            exists <- liftIO $ doesFileExist tfn
            unless exists $ do
              logger <& PersistingFile uri tfn `WithSeverity` Debug
              -- The bytes of the rope as they are, without making a 'Text' of the
              -- document: UTF-8, and we honour original file line endings
              liftIO $ Rope.writeFileUtf8 tfn (_file_text vf)
       in Just (tfn, action)

-- ---------------------------------------------------------------------

closeVFS :: (MonadState VFS m) => LogAction m (WithSeverity VfsLog) -> J.TMessage 'J.Method_TextDocumentDidClose -> m ()
closeVFS logger msg = do
  let J.DidCloseTextDocumentParams (J.TextDocumentIdentifier (J.toNormalizedUri -> uri)) = msg ^. J.params
  logger <& Closing uri `WithSeverity` Debug
  vfsMap . ix uri
    %= ( \mf ->
          case mf of
            Open f -> Closed $ toClosedVirtualFile f
            Closed f -> Closed f
       )

-- ---------------------------------------------------------------------

{- | Apply the list of changes.
 Changes should be applied in the order that they are
 received from the client.
-}
applyChanges :: (Monad m) => LogAction m (WithSeverity VfsLog) -> Rope -> [J.TextDocumentContentChangeEvent] -> m Rope
applyChanges logger = foldM (applyChange logger)

-- ---------------------------------------------------------------------

applyChange :: (Monad m) => LogAction m (WithSeverity VfsLog) -> Rope -> J.TextDocumentContentChangeEvent -> m Rope
applyChange logger str (J.TextDocumentContentChangeEvent (J.InL e))
  | J.Range (J.Position sl sc) (J.Position fl fc) <- e ^. J.range
  , txt <- e ^. J.text =
      changeChars logger str (Rope.Position (fromIntegral sl) (fromIntegral sc)) (Rope.Position (fromIntegral fl) (fromIntegral fc)) txt
applyChange _ _ (J.TextDocumentContentChangeEvent (J.InR e)) =
  pure $ Rope.fromText $ e ^. J.text

-- ---------------------------------------------------------------------

{- | Given a 'Rope', start and end positions, and some new text, replace
 the given range with the new text. If the given positions lie within
 a code point then this does nothing (returns the original 'Rope') and logs.
-}
changeChars :: (Monad m) => LogAction m (WithSeverity VfsLog) -> Rope -> Rope.Position -> Rope.Position -> Text -> m Rope
changeChars logger str start finish new
  -- An insertion, as every keystroke is: one position to look up rather than two.
  | start == finish = case utf16PositionToBytes start str of
      Nothing -> logger <& SplitInsideCodePoint start str `WithSeverity` Warning >> pure str
      Just i -> pure $ Rope.replace Bytes i i new str
  | otherwise = case utf16PositionToBytes finish str of
      Nothing -> logger <& SplitInsideCodePoint finish str `WithSeverity` Warning >> pure str
      Just j -> case utf16PositionToBytes start str of
        Nothing -> logger <& SplitInsideCodePoint start str `WithSeverity` Warning >> pure str
        -- A start beyond the finish is the finish, as when splitting what is before the finish.
        Just i -> pure $ Rope.replace Bytes (min i j) j new str

{- | The byte offset of a position in UTF-16 code units, or 'Nothing' if it lies
 within a code point. A column beyond the end of its line is the end of that
 line and a line beyond the last one is the end of the 'Rope', as the
 specification asks for. Logarithmic time: one descent of the 'Rope' finds the
 position and the start of its line, which the column reached is counted from.
-}
utf16PositionToBytes :: Rope.Position -> Rope -> Maybe Int
utf16PositionToBytes pos@(Rope.Position l c) str
  | reached lineStart loc == c = Just (Rope.bytes loc)
  -- Short of the column: either it was clamped to the end of the line, or it was
  -- rounded down to the start of a surrogate pair, the end of which is then one further.
  | uncurry reached (Rope.metricsAtLineAndPosition Utf16 (Rope.Position l (c + 1)) str) == c + 1 = Nothing
  | otherwise = Just (Rope.bytes loc)
 where
  (lineStart, loc) = Rope.metricsAtLineAndPosition Utf16 pos str
  reached base m = Rope.utf16Units m - Rope.utf16Units base

-- ---------------------------------------------------------------------

{- | A position, like a 'J.Position', but where the offsets in the line are measured in
 Unicode code points instead of UTF-16 code units.
-}
data CodePointPosition = CodePointPosition
  { _line :: J.UInt
  -- ^ Line position in a document (zero-based).
  , _character :: J.UInt
  -- ^ Character offset on a line in a document in *code points* (zero-based).
  }
  deriving (Show, Read, Eq, Ord)

{- | A range, like a 'J.Range', but where the offsets in the line are measured in
 Unicode code points instead of UTF-16 code units.
-}
data CodePointRange = CodePointRange
  { _start :: CodePointPosition
  -- ^ The range's start position.
  , _end :: CodePointPosition
  -- ^ The range's end position.
  }
  deriving (Show, Read, Eq, Ord)

makeFieldsNoPrefix ''CodePointPosition
makeFieldsNoPrefix ''CodePointRange

{- Note [Converting between code points and code units]
The 'Rope' knows the length of every subtree in code points and in code units, as well as its
lines. A location in one unit is therefore found, and told in the other, in time logarithmic
in the length of the document, however long the line is, and without building anything.

A column within the content of its line, as nearly all are, takes one descent of the 'Rope':
`Rope.metricsAtLineAndPosition` finds where the line starts and where the column is, in both
units, and their difference is the column in the other unit. It clamps a column that is out
of range to the end of the line and rounds one inside a code point down, which shows in the
column it reached falling short of the one asked for.

Such a column may still be a location: one in the line terminator, or just after it. So for
those we go the long way, which tells them from the ones where we should return `Nothing`:
- We look up where the line starts and where the next one does, in both units.
- We check the column against the length of the line, its line terminator included.
- We look up the location of the column, and subtract the start of the line in the other unit.
-}

{- | Where a line of a 'Rope.Rope' starts and where the one after it does (or the 'Rope.Rope'
 ends), in every unit. Logarithmic time.
-}
lineBounds :: Rope.Rope -> J.UInt -> Maybe (Rope.Metrics, Rope.Metrics)
lineBounds rope (fromIntegral -> l) = do
  -- Check for the line being out of bounds
  guard $ l < Rope.lineCount rope
  pure (Rope.metricsAt Lines l rope, Rope.metricsAt Lines (l + 1) rope)

{- | Given a virtual file, translate a 'CodePointPosition' in that file into a 'J.Position' in that file.

 Will return 'Nothing' if the requested position is out of bounds of the document.

 Logarithmic in the length of the document.
-}
codePointPositionToPosition :: VirtualFile -> CodePointPosition -> Maybe J.Position
codePointPositionToPosition vFile (CodePointPosition l c)
  -- See Note [Converting between code points and code units]
  | (lineStart, loc) <- Rope.metricsAtLineAndPosition Chars (Rope.Position (fromIntegral l) (fromIntegral c)) (_file_text vFile)
  , Rope.newlines lineStart == fromIntegral l
  , Rope.chars loc - Rope.chars lineStart == fromIntegral c =
      Just $ J.Position l (fromIntegral $ Rope.utf16Units loc - Rope.utf16Units lineStart)
codePointPositionToPosition vFile (CodePointPosition l c) = do
  let text = _file_text vFile
  (lineStart, lineEnd) <- lineBounds text l
  let target = Rope.chars lineStart + fromIntegral c
  guard $ target <= Rope.chars lineEnd
  let loc = Rope.metricsAt Chars target text
  return $ J.Position l (fromIntegral $ Rope.utf16Units loc - Rope.utf16Units lineStart)

{- | Given a virtual file, translate a 'CodePointRange' in that file into a 'J.Range' in that file.

 Will return 'Nothing' if any of the positions are out of bounds of the document.

 Logarithmic in the length of the document.
-}
codePointRangeToRange :: VirtualFile -> CodePointRange -> Maybe J.Range
codePointRangeToRange vFile (CodePointRange b e) =
  J.Range <$> codePointPositionToPosition vFile b <*> codePointPositionToPosition vFile e

{- | Given a virtual file, translate a 'J.Position' in that file into a 'CodePointPosition' in that file.

 Will return 'Nothing' if the requested position lies inside a code point, or if it is out of bounds of the document.

 Logarithmic in the length of the document.
-}
positionToCodePointPosition :: VirtualFile -> J.Position -> Maybe CodePointPosition
positionToCodePointPosition vFile (J.Position l c)
  -- See Note [Converting between code points and code units]
  | (lineStart, loc) <- Rope.metricsAtLineAndPosition Utf16 (Rope.Position (fromIntegral l) (fromIntegral c)) (_file_text vFile)
  , Rope.newlines lineStart == fromIntegral l
  , Rope.utf16Units loc - Rope.utf16Units lineStart == fromIntegral c =
      Just $ CodePointPosition l (fromIntegral $ Rope.chars loc - Rope.chars lineStart)
positionToCodePointPosition vFile (J.Position l c) = do
  let text = _file_text vFile
  (lineStart, lineEnd) <- lineBounds text l
  let target = Rope.utf16Units lineStart + fromIntegral c
  guard $ target <= Rope.utf16Units lineEnd
  let loc = Rope.metricsAt Utf16 target text
  -- An offset inside a code point is rounded down to its start
  guard $ Rope.utf16Units loc == target
  return $ CodePointPosition l (fromIntegral $ Rope.chars loc - Rope.chars lineStart)

{- | Given a virtual file, translate a 'J.Range' in that file into a 'CodePointRange' in that file.

 Will return 'Nothing' if any of the positions are out of bounds of the document.

 Logarithmic in the length of the document.
-}
rangeToCodePointRange :: VirtualFile -> J.Range -> Maybe CodePointRange
rangeToCodePointRange vFile (J.Range b e) =
  CodePointRange <$> positionToCodePointPosition vFile b <*> positionToCodePointPosition vFile e

rangeLinesFromVfs :: VirtualFile -> J.Range -> T.Text
rangeLinesFromVfs (VirtualFile _ _ ropetext _) (J.Range (J.Position lf _cf) (J.Position lt _ct)) =
  Rope.sliceText Lines (fromIntegral lf) (fromIntegral lt) ropetext
