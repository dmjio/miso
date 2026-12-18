// Launches the MisoLynx app and taps it where ../conformance-test.sh asks, as
// simctl cannot tap. The script passes a directory in CONFORMANCE_TAPS (as
// TEST_RUNNER_CONFORMANCE_TAPS to xcodebuild) and, for each tap, writes a file
// 1, 2, ... there holding "X Y", fractions of the screen's width and height,
// or "stop". The test launches the app, writes "ready", and answers each tap
// with 1.done, 2.done, ...
#import <XCTest/XCTest.h>

@interface TapServer : XCTestCase
@end

@implementation TapServer

- (void)testTaps {
  NSString *dir = NSProcessInfo.processInfo.environment[@"CONFORMANCE_TAPS"];
  if (dir == nil) {
    XCTFail(@"CONFORMANCE_TAPS is not set");
    return;
  }
  // XCUITest only taps an app it launched itself (one simctl launched counts as
  // not running).
  XCUIApplication *app = [[XCUIApplication alloc] initWithBundleIdentifier:@"io.dmj.MisoLynx"];
  [app launch];
  NSFileManager *files = NSFileManager.defaultManager;
  [files createFileAtPath:[dir stringByAppendingPathComponent:@"ready"] contents:nil attributes:nil];
  for (NSUInteger n = 1;; n++) {
    NSString *path = [dir stringByAppendingPathComponent:[NSString stringWithFormat:@"%lu", (unsigned long)n]];
    NSString *request;
    while ((request = [NSString stringWithContentsOfFile:path encoding:NSUTF8StringEncoding error:nil]) == nil) {
      [NSThread sleepForTimeInterval:0.1];
    }
    if ([request hasPrefix:@"stop"]) {
      return;
    }
    NSScanner *scanner = [NSScanner scannerWithString:request];
    double x = 0, y = 0;
    if (![scanner scanDouble:&x] || ![scanner scanDouble:&y]) {
      XCTFail(@"bad tap request %lu: %@", (unsigned long)n, request);
      return;
    }
    [[app coordinateWithNormalizedOffset:CGVectorMake(x, y)] tap];
    [files createFileAtPath:[path stringByAppendingString:@".done"] contents:nil attributes:nil];
  }
}

@end
