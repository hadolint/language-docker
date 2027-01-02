module Language.Docker.Syntax.Protocol where


import Prettyprinter


data Protocol
  = TCP
  | UDP
  | SCTP
  deriving (Show, Eq, Ord)


instance Pretty Protocol where
  pretty TCP = ""
  pretty UDP = "/udp"
  pretty SCTP = "/sctp"
