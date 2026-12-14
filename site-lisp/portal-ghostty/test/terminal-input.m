/* SPDX-License-Identifier: GPL-3.0-or-later */
/* Test-only event injection inside the disposable Emacs process.  Exercises
   AppKit event dispatch without Accessibility permission or global key events. */
#import <AppKit/AppKit.h>
#import <Carbon/Carbon.h>
#include <emacs-module.h>
#include <stdlib.h>
#include <string.h>

int plugin_is_GPL_compatible;
static __weak NSWindow *explicitWindow;

static NSWindow *activeWindow(void)
{
    if (explicitWindow) return explicitWindow;
    static __weak NSWindow *lastWindow;
    NSWindow *window = NSApp.keyWindow;
    // The desktop app may regain activation between tool calls. Keep local
    // injection addressed to this disposable Emacs window in that case.
    if (!window) {
        window = NSApp.mainWindow ?: lastWindow;
        [window makeKeyWindow];
    }
    lastWindow = window;
    return window;
}

static emacs_value targetFrame(emacs_env *env, ptrdiff_t nargs, emacs_value *args, void *data)
{
    (void)nargs; (void)data;
    explicitWindow = nil;
    if (!env->is_not_nil(env, args[0])) return env->intern(env, "t");
    ptrdiff_t size = 0;
    if (!env->copy_string_contents(env, args[0], NULL, &size)) return env->intern(env, "nil");
    char *bytes = malloc((size_t)size);
    if (!bytes) return env->intern(env, "nil");
    if (!env->copy_string_contents(env, args[0], bytes, &size)) { free(bytes); return env->intern(env, "nil"); }
    NSString *title = [NSString stringWithUTF8String:bytes];
    free(bytes);
    for (NSWindow *window in NSApp.windows) {
        if ([window.title isEqualToString:title]) { explicitWindow = window; break; }
    }
    return env->intern(env, explicitWindow ? "t" : "nil");
}

static emacs_value focusTarget(emacs_env *env, ptrdiff_t nargs, emacs_value *args, void *data)
{
    (void)nargs; (void)args; (void)data;
    [explicitWindow makeKeyAndOrderFront:nil];
    return env->intern(env, explicitWindow.isKeyWindow ? "t" : "nil");
}

static emacs_value key(emacs_env *env, ptrdiff_t nargs, emacs_value *args, void *data)
{
    emacs_value nilValue = env->intern(env, "nil");
    NSInteger code = env->extract_integer(env, args[0]);
    NSEventModifierFlags flags = (NSEventModifierFlags)env->extract_integer(env, args[1]);
    ptrdiff_t size = 0;
    if (!env->copy_string_contents(env, args[2], NULL, &size)) return nilValue;
    char *bytes = malloc((size_t)size);
    if (!bytes) return nilValue;
    if (!env->copy_string_contents(env, args[2], bytes, &size)) { free(bytes); return nilValue; }
    NSString *text = [[NSString alloc] initWithBytes:bytes length:(NSUInteger)(size - 1)
                                         encoding:NSUTF8StringEncoding];
    free(bytes);
    NSWindow *window = activeWindow();
    if (!window || !text) return nilValue;
    BOOL windowless = nargs > 3 && env->is_not_nil(env, args[3]);
    NSString *unmodified = text;
    if ((flags & NSEventModifierFlagControl) && text.length == 1) {
        unichar character = [text characterAtIndex:0];
        if (character <= 31) {
            // Match AppKit's unmodified character for control punctuation too
            // (e.g. C-] is byte 29, but charactersIgnoringModifiers is "]").
            character += character >= 1 && character <= 26 ? 'a' - 1 : '@';
            unmodified = [NSString stringWithCharacters:&character length:1];
        }
    }
    for (NSNumber *type in @[@(NSEventTypeKeyDown), @(NSEventTypeKeyUp)]) {
        NSEvent *event = [NSEvent keyEventWithType:type.unsignedIntegerValue
            location:NSZeroPoint modifierFlags:flags timestamp:NSProcessInfo.processInfo.systemUptime
            windowNumber:windowless ? 0 : window.windowNumber context:nil characters:text
            charactersIgnoringModifiers:unmodified isARepeat:NO keyCode:(unsigned short)code];
        if (data) [NSApp postEvent:event atStart:NO];
        else [NSApp sendEvent:event];
    }
    return env->intern(env, "t");
}

/* Compose TEXT in the targeted window's first responder as an input method
   does: as marked text or, with COMMIT, inserted, ending the composition.
   Emacs reads either only while it handles an event, so a one-shot monitor
   does this as Emacs's own event loop dispatches a posted F19 key. */
static emacs_value compose(emacs_env *env, ptrdiff_t nargs, emacs_value *args, void *data)
{
    (void)data;
    emacs_value nilValue = env->intern(env, "nil");
    ptrdiff_t size = 0;
    if (!env->copy_string_contents(env, args[0], NULL, &size)) return nilValue;
    char *bytes = malloc((size_t)size);
    if (!bytes) return nilValue;
    if (!env->copy_string_contents(env, args[0], bytes, &size)) { free(bytes); return nilValue; }
    NSString *text = [[NSString alloc] initWithBytes:bytes length:(NSUInteger)(size - 1)
                                         encoding:NSUTF8StringEncoding];
    free(bytes);
    NSWindow *window = activeWindow();
    if (!window || !text) return nilValue;
    BOOL commit = nargs > 1 && env->is_not_nil(env, args[1]);
    __block id monitor = [NSEvent addLocalMonitorForEventsMatchingMask:NSEventMaskKeyDown
                                                               handler:^NSEvent *(NSEvent *event) {
        if (event.window != window || event.keyCode != kVK_F19) return event;
        [NSEvent removeMonitor:monitor];
        monitor = nil;
        id<NSTextInputClient> client = (id<NSTextInputClient>)window.firstResponder;
        NSRange none = NSMakeRange(NSNotFound, 0);
        if (commit) [client insertText:text replacementRange:none];
        else [client setMarkedText:text selectedRange:NSMakeRange(text.length, 0) replacementRange:none];
        return nil;
    }];
    [NSApp postEvent:[NSEvent keyEventWithType:NSEventTypeKeyDown location:NSZeroPoint modifierFlags:0
                                       timestamp:NSProcessInfo.processInfo.systemUptime
                                    windowNumber:window.windowNumber context:nil characters:@""
                     charactersIgnoringModifiers:@"" isARepeat:NO keyCode:kVK_F19]
             atStart:NO];
    return env->intern(env, "t");
}

static emacs_value marked(emacs_env *env, ptrdiff_t nargs, emacs_value *args, void *data)
{
    (void)nargs; (void)args; (void)data;
    id responder = activeWindow().firstResponder;
    BOOL composing = [responder respondsToSelector:@selector(hasMarkedText)] && [responder hasMarkedText];
    return env->intern(env, composing ? "t" : "nil");
}

/* Describe who has the keyboard: the key window's title and the class of its
   first responder, for failure reports. */
static emacs_value responder(emacs_env *env, ptrdiff_t nargs, emacs_value *args, void *data)
{
    (void)nargs; (void)args; (void)data;
    NSWindow *window = NSApp.keyWindow;
    NSString *text = window
        ? [NSString stringWithFormat:@"%@ in %@ (%@active)",
              NSStringFromClass([window.firstResponder class]), window.title, NSApp.active ? @"" : @"in"]
        : [NSString stringWithFormat:@"no key window (%@active)", NSApp.active ? @"" : @"in"];
    return env->make_string(env, text.UTF8String, (ptrdiff_t)strlen(text.UTF8String));
}

int emacs_module_init(struct emacs_runtime *runtime)
{
    emacs_env *env = runtime->get_environment(runtime);
    emacs_value args[] = {
        env->intern(env, "portal-test-native-key"),
        env->make_function(env, 3, 4, key, "Send an AppKit key event: CODE FLAGS TEXT &optional WINDOWLESS.", NULL)
    };
    env->funcall(env, env->intern(env, "fset"), 2, args);
    args[0] = env->intern(env, "portal-test-native-post-key");
    args[1] = env->make_function(env, 3, 4, key,
        "Queue an AppKit key event: CODE FLAGS TEXT &optional WINDOWLESS.", (void *)1);
    env->funcall(env, env->intern(env, "fset"), 2, args);
    args[0] = env->intern(env, "portal-test-native-target-frame");
    args[1] = env->make_function(env, 1, 1, targetFrame,
        "Target a frame with TITLE for local test injection; nil restores active-window targeting.", NULL);
    env->funcall(env, env->intern(env, "fset"), 2, args);
    args[0] = env->intern(env, "portal-test-native-focus-target");
    args[1] = env->make_function(env, 0, 0, focusTarget,
        "Give the explicitly targeted native frame keyboard focus.", NULL);
    env->funcall(env, env->intern(env, "fset"), 2, args);
    args[0] = env->intern(env, "portal-test-compose");
    args[1] = env->make_function(env, 1, 2, compose,
        "Compose TEXT in the targeted frame as an input method does; COMMIT inserts it.", NULL);
    env->funcall(env, env->intern(env, "fset"), 2, args);
    args[0] = env->intern(env, "portal-test-responder");
    args[1] = env->make_function(env, 0, 0, responder,
        "Describe the key window and its first responder.", NULL);
    env->funcall(env, env->intern(env, "fset"), 2, args);
    args[0] = env->intern(env, "portal-test-marked-text");
    args[1] = env->make_function(env, 0, 0, marked,
        "Whether the targeted frame's first responder has marked text.", NULL);
    env->funcall(env, env->intern(env, "fset"), 2, args);
    return 0;
}
