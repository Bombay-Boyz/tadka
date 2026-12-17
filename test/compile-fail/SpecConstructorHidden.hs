module SpecConstructorHidden where

import Tadka

-- The constructor of DiagnosticSpec is not exported: a spec is built from
-- 'defaultSpec' or 'diagnosticSpec', so adding a field never breaks one.
bad :: DiagnosticSpec
bad = DiagnosticSpec
