\name{prepareViewerLaunch}
\alias{prepareViewerLaunch}
\title{Prepare a private launch index for an existing thin Viewer Pack}
\usage{prepareViewerLaunch(file)}
\arguments{\item{file}{A thin HDF5 CRB with a Viewer Pack and categorical main group.}}
\value{The index path, invisibly.}
\description{Keeps the original CRB and Pack unchanged. The local index contains
metadata and the displayed axes of canonical projections. Treat it as sensitive
data. It requires a trusted local cache and a trusted CRB. Set
\code{CEREBRO_VIEWER_INDEX_DIR} before preparing and launching to use a
different cache root. Remove the returned file to disable the index.}
