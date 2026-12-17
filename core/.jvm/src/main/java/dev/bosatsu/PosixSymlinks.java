package dev.bosatsu;

import com.sun.jna.Library;
import com.sun.jna.Native;
import com.sun.jna.NativeLong;
import java.io.IOException;
import java.nio.file.AccessDeniedException;
import java.nio.file.FileAlreadyExistsException;
import java.nio.file.NoSuchFileException;
import java.nio.file.NotDirectoryException;
import java.util.Arrays;
import java.util.List;
import org.graalvm.nativeimage.ImageInfo;
import org.graalvm.nativeimage.PinnedObject;
import org.graalvm.nativeimage.Platform;
import org.graalvm.nativeimage.Platforms;
import org.graalvm.nativeimage.c.CContext;
import org.graalvm.nativeimage.c.function.CFunction;
import org.graalvm.nativeimage.c.type.CCharPointer;
import org.graalvm.nativeimage.c.type.CIntPointer;
import org.graalvm.nativeimage.c.type.CTypeConversion;
import org.graalvm.word.SignedWord;
import org.graalvm.word.UnsignedWord;
import org.graalvm.word.WordFactory;

/** The JDK's Path API can rewrite the spelling of a link target, and
 * Files.createLink can follow a source symlink on macOS.
 */
final class PosixSymlinks {
    private PosixSymlinks() {}

    private interface LibC extends Library {
        LibC LIB = Native.load("c", LibC.class);
        int symlink(byte[] target, byte[] link);
        int linkat(int from, byte[] existing, int to, byte[] link, int flags);
        NativeLong readlink(byte[] link, byte[] target, NativeLong capacity);
    }

    static void create(byte[] target, byte[] link) throws IOException {
        boolean darwin = isDarwin();
        byte[] targetName = cString(target);
        byte[] linkName = cString(link);
        int result;
        try {
            result = ImageInfo.inImageCode()
                    ? Linked.create(targetName, linkName)
                    : withErrno(LibC.LIB.symlink(targetName, linkName));
        } catch (LinkageError e) {
            throw new UnsupportedOperationException("symlink unavailable", e);
        }
        if (result < 0) throw error(-result, "symlink", darwin);
    }

    static final class CrossDeviceLinkException extends IOException {}

    static void hardLink(byte[] existing, byte[] link) throws IOException {
        boolean darwin = isDarwin();
        // linkat with flags 0 links the entry itself on both platforms.
        int cwd = darwin ? -2 : -100; // AT_FDCWD
        byte[] src = cString(existing);
        byte[] dst = cString(link);
        int result;
        try {
            result = ImageInfo.inImageCode()
                    ? Linked.hardLink(cwd, src, dst)
                    : withErrno(LibC.LIB.linkat(cwd, src, cwd, dst, 0));
        } catch (LinkageError e) {
            throw new UnsupportedOperationException("linkat unavailable", e);
        }
        if (result == -18) throw new CrossDeviceLinkException(); // EXDEV
        if (result < 0) throw error(-result, "linkat", darwin);
    }

    static byte[] read(byte[] link) throws IOException {
        boolean darwin = isDarwin();
        byte[] linkName = cString(link);
        int capacity = 256;
        try {
            while (true) {
                byte[] target = new byte[capacity];
                int size = ImageInfo.inImageCode()
                        ? Linked.read(linkName, target)
                        : withErrno(LibC.LIB.readlink(
                                linkName, target, new NativeLong(capacity)).intValue());
                if (size < 0) throw error(-size, "readlink", darwin);
                if (size < capacity) return Arrays.copyOf(target, size);
                if (capacity > Integer.MAX_VALUE / 2)
                    throw new IOException("symlink target is too long");
                // A full buffer can be truncated. Retry without a separate stat.
                capacity *= 2;
            }
        } catch (LinkageError e) {
            throw new UnsupportedOperationException("readlink unavailable", e);
        }
    }

    private static boolean isDarwin() {
        return switch (System.getProperty("os.name")) {
            case "Mac OS X" -> true;
            case "Linux" -> false;
            default -> throw new UnsupportedOperationException("POSIX symlinks unavailable");
        };
    }

    private static byte[] cString(byte[] bytes) {
        if (bytes.length == 0) throw new IllegalArgumentException("empty path");
        for (byte b : bytes) if (b == 0) throw new IllegalArgumentException("NUL in path");
        return Arrays.copyOf(bytes, Math.addExact(bytes.length, 1));
    }

    private static int withErrno(int result) {
        return result < 0 ? -Native.getLastError() : result;
    }

    private static IOException error(int errno, String operation, boolean darwin) {
        if (darwin ? errno == 45 || errno == 78 || errno == 102 : errno == 38 || errno == 95)
            throw new UnsupportedOperationException(operation);
        return switch (errno) {
            case 1, 13 -> new AccessDeniedException(operation);
            case 2 -> new NoSuchFileException(operation);
            case 17 -> new FileAlreadyExistsException(operation);
            case 20 -> new NotDirectoryException(operation);
            case 22 -> throw new IllegalArgumentException(operation);
            default -> new IOException(operation + " errno " + errno);
        };
    }

    @Platforms({Platform.DARWIN.class, Platform.LINUX.class})
    @CContext(Headers.class)
    private static final class Linked {
        @CFunction private static native int symlink(CCharPointer target, CCharPointer link);
        @CFunction private static native int linkat(
                int from, CCharPointer existing, int to, CCharPointer link, int flags);
        @CFunction private static native SignedWord readlink(
                CCharPointer link, CCharPointer target, UnsignedWord capacity);

        @Platforms(Platform.DARWIN.class)
        @CFunction("__error") private static native CIntPointer darwinErrno();

        @Platforms(Platform.LINUX.class)
        @CFunction("__errno_location") private static native CIntPointer linuxErrno();

        private static CIntPointer errnoAddress() {
            if (Platform.includedIn(Platform.DARWIN.class)) return darwinErrno();
            return linuxErrno();
        }

        static int create(byte[] target, byte[] link) {
            try (var a = CTypeConversion.toCBytes(target); var b = CTypeConversion.toCBytes(link)) {
                CIntPointer errno = errnoAddress();
                int result = symlink(a.get(), b.get());
                return result < 0 ? -errno.read() : result;
            }
        }

        static int hardLink(int cwd, byte[] existing, byte[] link) {
            try (var a = CTypeConversion.toCBytes(existing); var b = CTypeConversion.toCBytes(link)) {
                CIntPointer errno = errnoAddress();
                int result = linkat(cwd, a.get(), cwd, b.get(), 0);
                return result < 0 ? -errno.read() : result;
            }
        }

        static int read(byte[] link, byte[] target) {
            try (var name = CTypeConversion.toCBytes(link); var buffer = PinnedObject.create(target)) {
                CIntPointer errno = errnoAddress();
                int size = (int) readlink(name.get(), buffer.addressOfArrayElement(0),
                        WordFactory.unsigned(target.length)).rawValue();
                return size < 0 ? -errno.read() : size;
            }
        }
    }

    static final class Headers implements CContext.Directives {
        @Override
        public List<String> getHeaderFiles() {
            return List.of("<unistd.h>", "<errno.h>");
        }
    }
}
