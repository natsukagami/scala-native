package scala.scalanative.javalibintf;

/**
 * Utilities to extract an Unix socket file descriptor from a [[java.net.Socket]] or
 * [[java.net.ServerSocket]].
 */
public final class SocketFd {
  private SocketFd() {}
   /**
   * Returns the underlying file descriptor as an UNIX fd from a 
   * {@link java.io.FileDescriptor}.
   */
   public static final int ofSocket(java.net.Socket socket) {
    throw new AssertionError("stub");
  }
   /**
   * Returns the underlying file descriptor as a Windows handle from a 
   * {@link java.io.FileDescriptor}.
   */
   public static final int ofServerSocket(java.net.ServerSocket socket) {
    throw new AssertionError("stub");
  }
}

