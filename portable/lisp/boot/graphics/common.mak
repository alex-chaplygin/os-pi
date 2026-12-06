VIDEO=../ostream.lsp ../sys/pci.lsp ../sys/video/vmware.lsp                     
GRAPHICS=$(BASELISP) $(VIDEO) matrix.lsp image.lsp screen.lsp backend.lsp frontend.lsp                                                                         
ASCII_GRAPHICS=$(GRAPHICS) ascii-backend.lsp 