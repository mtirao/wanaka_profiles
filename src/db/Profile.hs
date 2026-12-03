{-# language BlockArguments #-}
{-# language DeriveAnyClass #-}
{-# language DeriveGeneric #-}
{-# language DerivingVia #-}
{-# language DuplicateRecordFields #-}
{-# language OverloadedStrings #-}
{-# language StandaloneDeriving #-}
{-# language TypeFamilies #-}

module Profile (findProfile, toProfileDTO, insertProfile, deleteProfile, updateProfile) where

import Control.Monad.IO.Class
import Data.Int (Int32, Int64)
import Data.Text (Text, unpack, pack)
import qualified Data.Text.Lazy as TL
--import qualified Data.Text.Internal as TI
import Data.Time (LocalTime)
import GHC.Generics (Generic)
import Hasql.Session (statement)

import Rel8
import Prelude hiding (filter, null)

import Hasql.Pool (Pool, UsageError, use)
import ProfileDTO

-- Rel8 Schemma Definitions
data Profile f = Profile
    {cellPhone :: Column f Text
    , email :: Column f Text
    , firstName :: Column f Text
    , lastName :: Column f Text
    , phone :: Column f Text
    , gender :: Column f Text
    , address :: Column f Text
    , city :: Column f Text
    , userId :: Column f Text
    }
    deriving (Generic, Rel8able)

deriving stock instance f ~ Rel8.Result => Show (Profile f)

profileSchema :: TableSchema (Profile Name)
profileSchema = TableSchema
    { name = "profiles"
    , columns = Profile
        { cellPhone = "cell_phone"
        , email = "email"
        , firstName= "first_name"
        , lastName = "last_name"
        , phone = "phone"
        , gender = "gender"
        , address = "address"
        , city = "city"
        , userId = "user_id"
        }
    }

-- Functions
-- GET
findProfile :: Text -> Pool -> IO (Either UsageError [Profile Result])
findProfile userId pool = do
                            let query = select $ do
                                            p <- each profileSchema
                                            where_ $ (p.userId ==. lit userId)
                                            return p
                            use pool (statement () (run query))

-- INSERT
insertProfile :: Text -> ProfileDTO -> Pool -> IO (Either UsageError [Text])
insertProfile u p pool = do
                            use pool (statement () (run (insert1 u p)))

insert1 :: Text -> ProfileDTO -> Rel8.Statement (Query (Expr Text))
insert1 u p = insert $ Insert
            { into = profileSchema
            , rows = values [ Profile (lit $ getCellPhone p) (lit $ getEmail p) (lit $ getFirstName p) (lit $ getLastName p) (lit $ getPhone p) (lit $ getGender p) (lit $ getAddress p) (lit $ getCity p) (lit u)]
            , returning = Returning (.userId)
            , onConflict = Abort
            }

-- DELETE
deleteProfile :: Text -> Pool -> IO (Either UsageError [Text])
deleteProfile u pool = do
                        use pool (statement () (run (delete1 u)))

delete1 :: Text -> Rel8.Statement (Query (Expr Text))
delete1 u  = delete $ Delete
            { from = profileSchema
            , using = pure ()
            , deleteWhere = \t ui -> (ui.userId ==. lit u)
            , returning = Returning (.userId)
            }

-- UPDATE
updateProfile :: Text -> ProfileDTO -> Pool -> IO (Either UsageError [Text])
updateProfile u p pool = do
                        use pool (statement () (run (update1 u p)))

update1 :: Text -> ProfileDTO -> Rel8.Statement (Query (Expr Text))
update1 u p  = update $ Update
            { target = profileSchema
            , from = pure ()
            , set = \_ row -> Profile (lit $ getCellPhone p) (lit $ getEmail p) (lit $ getFirstName p) (lit $ getLastName p) (lit $ getPhone p) (lit $ getGender p) (lit $ getAddress p) (lit $ getCity p) row.userId
            , updateWhere = \t ui -> (ui.userId ==. lit u)
            , returning = Returning (.userId)
            }

-- Helpers
toProfileDTO :: Profile Result -> ProfileDTO
toProfileDTO p = ProfileDTO (TL.fromStrict p.cellPhone) (TL.fromStrict p.email) (TL.fromStrict p.firstName) (TL.fromStrict p.lastName) (TL.fromStrict p.phone) (TL.fromStrict p.gender) (TL.fromStrict p.address)  (TL.fromStrict  p.city)


