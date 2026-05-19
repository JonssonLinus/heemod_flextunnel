\name{define_tunnel_groups}
\alias{define_tunnel_groups}
\title{Define Grouped Tunnel States}
\usage{
define_tunnel_groups(...)
}
\arguments{
\item{...}{Named character vectors of state names.}
}
\value{
An object of class \code{tunnel_groups}.
}
\description{
Declare sets of states that should share a common tunnel counter.
When patients move between states within the same group, the
\code{tunnel_time} counter continues instead of resetting.
}
