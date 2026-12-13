package dev.bosatsu;

import com.sun.jna.Library;
import com.sun.jna.Native;
import java.io.IOException;
import java.nio.file.AccessDeniedException;
import java.nio.file.DirectoryNotEmptyException;
import java.nio.file.NoSuchFileException;
import java.nio.file.NotDirectoryException;
import java.util.Arrays;
import java.util.List;
import org.graalvm.nativeimage.ImageInfo;
import org.graalvm.nativeimage.Platform;
import org.graalvm.nativeimage.Platforms;
import org.graalvm.nativeimage.c.CContext;
import org.graalvm.nativeimage.c.function.CFunction;
import org.graalvm.nativeimage.c.type.CCharPointer;
import org.graalvm.nativeimage.c.type.CIntPointer;
import org.graalvm.nativeimage.c.type.CTypeConversion;

/** The macOS JDK can lack SecureDirectoryStream. Files.delete chooses the
 * kind by inspecting the path, so it cannot implement typed removal.
 * Use exactly one unlink or rmdir, also in a native-image CLI.
 */
final class DarwinRemove {
    private DarwinRemove() {}

    private interface LibC extends Library {
        LibC LIB = Native.load("c", LibC.class);
        int unlink(byte[] path);
        int rmdir(byte[] path);
    }

    static void remove(byte[] path, boolean directory) throws IOException {
        if (path.length == 0) throw new IllegalArgumentException();
        for (byte b : path) if (b == 0) throw new IllegalArgumentException();
        byte[] name = Arrays.copyOf(path, Math.addExact(path.length, 1));
        int error;
        try {
            if (ImageInfo.inImageCode()) {
                if (!Platform.includedIn(Platform.DARWIN.class))
                    throw new UnsupportedOperationException();
                error = Linked.remove(name, directory);
            } else {
                int rc = directory ? LibC.LIB.rmdir(name) : LibC.LIB.unlink(name);
                error = rc == 0 ? 0 : Native.getLastError();
            }
        } catch (LinkageError e) {
            throw new UnsupportedOperationException("Darwin removal unavailable", e);
        }
        String operation = directory ? "rmdir" : "unlink";
        switch (error) {
            case 0: return;
            case 1: case 13: throw new AccessDeniedException(operation);
            case 2: throw new NoSuchFileException(operation);
            case 20: throw new NotDirectoryException(operation);
            case 66: throw new DirectoryNotEmptyException(operation);
            default: throw new IOException(operation + " errno " + error);
        }
    }

    @Platforms(Platform.DARWIN.class)
    @CContext(Headers.class)
    private static final class Linked {
        @CFunction private static native int unlink(CCharPointer path);
        @CFunction private static native int rmdir(CCharPointer path);
        @CFunction("__error") private static native CIntPointer errnoAddress();

        static int remove(byte[] path, boolean directory) {
            try (var name = CTypeConversion.toCBytes(path)) {
                CIntPointer errno = errnoAddress();
                int rc = directory ? rmdir(name.get()) : unlink(name.get());
                return rc == 0 ? 0 : errno.read();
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
