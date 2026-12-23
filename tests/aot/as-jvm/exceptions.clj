;; The exceptions of Java by their names, with what they extend.
(def names '[java.io.CharConversionException java.io.EOFException java.io.FileNotFoundException java.io.IOError java.io.IOException java.io.InterruptedIOException
java.io.InvalidClassException java.io.InvalidObjectException java.io.NotActiveException java.io.NotSerializableException java.io.ObjectStreamException
java.io.OptionalDataException java.io.StreamCorruptedException java.io.SyncFailedException java.io.UTFDataFormatException java.io.UncheckedIOException
java.io.UnsupportedEncodingException java.io.WriteAbortedException java.lang.AbstractMethodError java.lang.ArithmeticException
java.lang.ArrayIndexOutOfBoundsException java.lang.ArrayStoreException java.lang.AssertionError java.lang.BootstrapMethodError
java.lang.ClassCastException java.lang.ClassCircularityError java.lang.ClassFormatError java.lang.ClassNotFoundException
java.lang.CloneNotSupportedException java.lang.EnumConstantNotPresentException java.lang.Error java.lang.Exception
java.lang.ExceptionInInitializerError java.lang.IllegalAccessError java.lang.IllegalAccessException java.lang.IllegalArgumentException
java.lang.IllegalCallerException java.lang.IllegalMonitorStateException java.lang.IllegalStateException java.lang.IllegalThreadStateException
java.lang.IncompatibleClassChangeError java.lang.IndexOutOfBoundsException java.lang.InstantiationError java.lang.InstantiationException
java.lang.InternalError java.lang.InterruptedException java.lang.LayerInstantiationException java.lang.LinkageError java.lang.MatchException
java.lang.NegativeArraySizeException java.lang.NoClassDefFoundError java.lang.NoSuchFieldError java.lang.NoSuchFieldException
java.lang.NoSuchMethodError java.lang.NoSuchMethodException java.lang.NullPointerException java.lang.NumberFormatException java.lang.OutOfMemoryError
java.lang.ReflectiveOperationException java.lang.RuntimeException java.lang.SecurityException java.lang.StackOverflowError
java.lang.StringIndexOutOfBoundsException java.lang.TypeNotPresentException java.lang.UnknownError java.lang.UnsatisfiedLinkError
java.lang.UnsupportedClassVersionError java.lang.UnsupportedOperationException java.lang.VerifyError java.lang.VirtualMachineError
java.lang.WrongThreadException java.lang.annotation.AnnotationFormatError java.lang.annotation.AnnotationTypeMismatchException
java.lang.annotation.IncompleteAnnotationException java.lang.instrument.IllegalClassFormatException java.lang.instrument.UnmodifiableClassException
java.lang.instrument.UnmodifiableModuleException java.lang.invoke.LambdaConversionException java.lang.invoke.StringConcatException
java.lang.invoke.WrongMethodTypeException java.lang.module.FindException java.lang.module.InvalidModuleDescriptorException
java.lang.module.ResolutionException java.lang.reflect.GenericSignatureFormatError java.lang.reflect.InaccessibleObjectException
java.lang.reflect.InvocationTargetException java.lang.reflect.MalformedParameterizedTypeException java.lang.reflect.MalformedParametersException
java.lang.reflect.UndeclaredThrowableException java.net.BindException java.net.ConnectException java.net.HttpRetryException
java.net.MalformedURLException java.net.NoRouteToHostException java.net.PortUnreachableException java.net.ProtocolException java.net.SocketException
java.net.SocketTimeoutException java.net.URISyntaxException java.net.UnknownHostException java.net.UnknownServiceException
java.net.http.HttpConnectTimeoutException java.net.http.HttpTimeoutException java.net.http.WebSocketHandshakeException
java.nio.BufferOverflowException java.nio.BufferUnderflowException java.nio.InvalidMarkException java.nio.ReadOnlyBufferException
java.nio.channels.AcceptPendingException java.nio.channels.AlreadyBoundException java.nio.channels.AlreadyConnectedException
java.nio.channels.AsynchronousCloseException java.nio.channels.CancelledKeyException java.nio.channels.ClosedByInterruptException
java.nio.channels.ClosedChannelException java.nio.channels.ClosedSelectorException java.nio.channels.ConnectionPendingException
java.nio.channels.FileLockInterruptionException java.nio.channels.IllegalBlockingModeException java.nio.channels.IllegalChannelGroupException
java.nio.channels.IllegalSelectorException java.nio.channels.InterruptedByTimeoutException java.nio.channels.NoConnectionPendingException
java.nio.channels.NonReadableChannelException java.nio.channels.NonWritableChannelException java.nio.channels.NotYetBoundException
java.nio.channels.NotYetConnectedException java.nio.channels.OverlappingFileLockException java.nio.channels.ReadPendingException
java.nio.channels.ShutdownChannelGroupException java.nio.channels.UnresolvedAddressException java.nio.channels.UnsupportedAddressTypeException
java.nio.channels.WritePendingException java.nio.charset.CharacterCodingException java.nio.charset.CoderMalfunctionError
java.nio.charset.IllegalCharsetNameException java.nio.charset.MalformedInputException java.nio.charset.UnmappableCharacterException
java.nio.charset.UnsupportedCharsetException java.nio.file.AccessDeniedException java.nio.file.AtomicMoveNotSupportedException
java.nio.file.ClosedDirectoryStreamException java.nio.file.ClosedFileSystemException java.nio.file.ClosedWatchServiceException
java.nio.file.DirectoryIteratorException java.nio.file.DirectoryNotEmptyException java.nio.file.FileAlreadyExistsException
java.nio.file.FileSystemAlreadyExistsException java.nio.file.FileSystemException java.nio.file.FileSystemLoopException
java.nio.file.FileSystemNotFoundException java.nio.file.InvalidPathException java.nio.file.NoSuchFileException java.nio.file.NotDirectoryException
java.nio.file.NotLinkException java.nio.file.ProviderMismatchException java.nio.file.ProviderNotFoundException
java.nio.file.ReadOnlyFileSystemException java.nio.file.attribute.UserPrincipalNotFoundException java.security.AccessControlException
java.security.DigestException java.security.GeneralSecurityException java.security.InvalidAlgorithmParameterException
java.security.InvalidKeyException java.security.InvalidParameterException java.security.KeyException java.security.KeyManagementException
java.security.KeyStoreException java.security.NoSuchAlgorithmException java.security.NoSuchProviderException java.security.PrivilegedActionException
java.security.ProviderException java.security.SignatureException java.security.UnrecoverableEntryException java.security.UnrecoverableKeyException
java.security.cert.CRLException java.security.cert.CertPathBuilderException java.security.cert.CertPathValidatorException
java.security.cert.CertStoreException java.security.cert.CertificateEncodingException java.security.cert.CertificateException
java.security.cert.CertificateExpiredException java.security.cert.CertificateNotYetValidException java.security.cert.CertificateParsingException
java.security.cert.CertificateRevokedException java.security.spec.InvalidKeySpecException java.security.spec.InvalidParameterSpecException
java.sql.BatchUpdateException java.sql.SQLClientInfoException java.sql.SQLDataException java.sql.SQLException java.sql.SQLFeatureNotSupportedException
java.sql.SQLIntegrityConstraintViolationException java.sql.SQLInvalidAuthorizationSpecException java.sql.SQLNonTransientConnectionException
java.sql.SQLNonTransientException java.sql.SQLRecoverableException java.sql.SQLSyntaxErrorException java.sql.SQLTimeoutException
java.sql.SQLTransactionRollbackException java.sql.SQLTransientConnectionException java.sql.SQLTransientException java.text.ParseException
java.time.DateTimeException java.time.format.DateTimeParseException java.time.temporal.UnsupportedTemporalTypeException
java.time.zone.ZoneRulesException java.util.ConcurrentModificationException java.util.DuplicateFormatFlagsException java.util.EmptyStackException
java.util.FormatFlagsConversionMismatchException java.util.FormatterClosedException java.util.IllegalFormatCodePointException
java.util.IllegalFormatConversionException java.util.IllegalFormatException java.util.IllegalFormatFlagsException
java.util.IllegalFormatPrecisionException java.util.IllegalFormatWidthException java.util.IllformedLocaleException java.util.InputMismatchException
java.util.InvalidPropertiesFormatException java.util.MissingFormatArgumentException java.util.MissingFormatWidthException
java.util.MissingResourceException java.util.NoSuchElementException java.util.ServiceConfigurationError java.util.TooManyListenersException
java.util.UnknownFormatConversionException java.util.UnknownFormatFlagsException java.util.concurrent.BrokenBarrierException
java.util.concurrent.CancellationException java.util.concurrent.CompletionException java.util.concurrent.ExecutionException
java.util.concurrent.RejectedExecutionException java.util.concurrent.StructureViolationException java.util.concurrent.TimeoutException
java.util.jar.JarException java.util.prefs.BackingStoreException java.util.prefs.InvalidPreferencesFormatException
java.util.regex.PatternSyntaxException java.util.zip.DataFormatException java.util.zip.ZipError java.util.zip.ZipException
javax.crypto.AEADBadTagException javax.crypto.BadPaddingException javax.crypto.DecapsulateException javax.crypto.ExemptionMechanismException
javax.crypto.IllegalBlockSizeException javax.crypto.NoSuchPaddingException javax.crypto.ShortBufferException javax.net.ssl.SSLException
javax.net.ssl.SSLHandshakeException javax.net.ssl.SSLKeyException javax.net.ssl.SSLPeerUnverifiedException javax.net.ssl.SSLProtocolException
javax.security.auth.DestroyFailedException javax.security.auth.RefreshFailedException javax.security.auth.callback.UnsupportedCallbackException
javax.security.auth.login.AccountException javax.security.auth.login.AccountExpiredException javax.security.auth.login.AccountLockedException
javax.security.auth.login.AccountNotFoundException javax.security.auth.login.CredentialException javax.security.auth.login.CredentialExpiredException
javax.security.auth.login.CredentialNotFoundException javax.security.auth.login.FailedLoginException javax.security.auth.login.LoginException
javax.security.cert.CertificateEncodingException javax.security.cert.CertificateException javax.security.cert.CertificateExpiredException
javax.security.cert.CertificateNotYetValidException javax.security.cert.CertificateParsingException javax.security.sasl.AuthenticationException
javax.security.sasl.SaslException])
(defn above [^Class c] (map #(.getName ^Class %) (take-while some? (iterate #(.getSuperclass ^Class %) (.getSuperclass c)))))
(doseq [n names] (println n (try (above (Class/forName (str n))) (catch ClassNotFoundException _ "not found"))))
(defn caught [f] (try (f) (catch RuntimeException _ :runtime) (catch java.io.IOException _ :io) (catch Exception _ :checked)))
(println (map caught [#(throw (java.security.InvalidKeyException. "x")) #(throw (java.security.ProviderException. "x")) #(throw (javax.crypto.BadPaddingException. "x"))
                      #(throw (java.security.cert.CertificateException. "x")) #(throw (javax.net.ssl.SSLHandshakeException. "x")) #(throw (java.nio.channels.CancelledKeyException.))]))
(println (map #(instance? java.security.GeneralSecurityException %) [(javax.crypto.AEADBadTagException. "x") (java.security.DigestException. "x") (java.io.IOException. "x")]))
