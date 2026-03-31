package scala.scalanative.javalibintf {
  import java.net.{SocketFd => JavaSocket}
  object SocketFd {
    def ofSocket(s: java.net.Socket) = JavaSocket.socketFd(s)
    def ofServerSocket(ss: java.net.ServerSocket) =
      JavaSocket.serverSocketFd(ss)
  }
}

package java.io {
  object FileDescriptorFd {
    def fd(f: FileDescriptor) = f.fd
  }
}

package java.net {
  object SocketFd {
    def socketFd(s: Socket) = java.io.FileDescriptorFd.fd(s.impl.fd)
    def serverSocketFd(s: ServerSocket) =
      java.io.FileDescriptorFd.fd(s.impl.fd)
  }
}
