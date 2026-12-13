// Copies one file and checks its SHA-256, reading the source only once.
//
//   java HashCopy.java SOURCE DESTINATION EXPECTED_SHA256 DESCRIPTION
//
// Repository rules run this with a pinned JDK to verify local toolchain
// files without going through Bazel's downloader or repository cache. The
// bytes that are hashed are the bytes that are copied, and DESTINATION
// appears only after they match EXPECTED_SHA256, so a missing or substituted
// file aborts resolution without leaving a partial copy. On success the
// digest is printed to stdout; on failure the reason goes to stderr.

import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.HexFormat;

public final class HashCopy {
  private HashCopy() {}

  /** A failure whose message is the complete diagnostic. */
  private static final class Failure extends Exception {
    Failure(String message) {
      super(message, null, false, false);
    }
  }

  public static void main(String[] args) {
    try {
      System.out.println(run(args));
    } catch (Failure failure) {
      System.err.println(failure.getMessage());
      System.exit(1);
    }
  }

  private static String run(String[] args) throws Failure {
    if (args.length != 4) {
      throw new Failure("usage: HashCopy SOURCE DESTINATION EXPECTED_SHA256 DESCRIPTION");
    }
    Path source = Path.of(args[0]);
    Path destination = Path.of(args[1]);
    String expected = args[2];
    String description = args[3];
    if (!Files.isRegularFile(source)) {
      throw new Failure("missing " + description + ": no file at " + source);
    }
    Path partial = destination.resolveSibling(destination.getFileName() + ".partial");
    try {
      String actual = copy(source, partial, description);
      if (!actual.equals(expected)) {
        throw new Failure(description + " SHA-256 mismatch for " + source + ": expected "
            + expected + ", found " + actual);
      }
      try {
        Files.move(partial, destination, StandardCopyOption.REPLACE_EXISTING,
            StandardCopyOption.ATOMIC_MOVE);
      } catch (IOException e) {
        throw new Failure("cannot move " + partial + " to " + destination + ": " + e);
      }
      return actual;
    } catch (Failure failure) {
      discard(partial);
      throw failure;
    }
  }

  // Hashes source while copying it to partial, and names the side that fails.
  private static String copy(Path source, Path partial, String description) throws Failure {
    MessageDigest digest;
    try {
      digest = MessageDigest.getInstance("SHA-256");
    } catch (NoSuchAlgorithmException e) {
      throw new Failure("SHA-256 is unavailable: " + e);
    }
    byte[] buffer = new byte[1 << 16];
    try (InputStream in = Files.newInputStream(source)) {
      OutputStream out;
      try {
        out = Files.newOutputStream(partial);
      } catch (IOException e) {
        throw new Failure("cannot create " + partial + " for " + description + ": " + e);
      }
      boolean closed = false;
      try {
        int read;
        while ((read = in.read(buffer)) >= 0) {
          digest.update(buffer, 0, read);
          try {
            out.write(buffer, 0, read);
          } catch (IOException e) {
            throw new Failure("cannot write " + partial + " for " + description + ": " + e);
          }
        }
        try {
          out.close();
          closed = true;
        } catch (IOException e) {
          throw new Failure("cannot write " + partial + " for " + description + ": " + e);
        }
      } finally {
        if (!closed) {
          try {
            out.close();
          } catch (IOException ignored) {
            // The failure already being reported is the useful one.
          }
        }
      }
    } catch (IOException e) {
      throw new Failure("cannot read " + description + " " + source + ": " + e);
    }
    return HexFormat.of().formatHex(digest.digest());
  }

  // Bazel discards a failed repository's directory, so a partial file that
  // cannot be deleted is harmless; never let cleanup hide the original error.
  private static void discard(Path partial) {
    try {
      Files.deleteIfExists(partial);
    } catch (IOException ignored) {
      // See above.
    }
  }
}
