package com.monicahq.mcp.config;

/**
 * Server version, read from the jar manifest (Implementation-Version, written by
 * the Gradle bootJar task from the project version).
 */
public final class ServerVersion {

    private static final String VALUE = resolve();

    private ServerVersion() {
    }

    public static String get() {
        return VALUE;
    }

    private static String resolve() {
        String version = ServerVersion.class.getPackage().getImplementationVersion();
        return version != null ? version : "dev";
    }
}
