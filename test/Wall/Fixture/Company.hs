module Wall.Fixture.Company (
  Company,
  CompanyMasons (..),
  companyRegistry,
  companyMasons,
  Extras,
  ExtrasMasons (..),
  Everything,
  EverythingMasons (..),
  everythingRegistry,
  everythingMasons,
  audit,
  worldCompany,
) where

import Data.IORef (IORef)

import Wall.Fixture
import Wall.Fixture.Billing (Invoicing, InvoicingMasons, pureInvoicing)
import Wall.TH

audit :: Brick () () ()
audit =
  brick "audit"
    & description "Record an audit entry"
    & exampleInput ()

$(deriveRegistry "Extras" ['audit])

$(composeRegistry "Company" [''Demo, ''Invoicing])

$(composeRegistry "Everything" [''Company, ''Extras])

worldCompany :: IORef World -> CompanyMasons IO
worldCompany world = CompanyMasons {masonsDemo = worldMasons world, masonsInvoicing = pureInvoicing}
