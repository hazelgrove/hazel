// clang -framework Cocoa -fobjc-arc field.m -o field
// ./field cases.json > selection.json. In each [text,...chords] the caret is ¦ and the anchor §.
#import <Cocoa/Cocoa.h>
@interface Field : NSTextView
@property (strong) NSMutableArray *trace;
@end
@implementation Field
- (void)doCommandBySelector:(SEL)s {
    [self.trace addObject:NSStringFromSelector(s)];
    [super doCommandBySelector:s];
}
@end

NSEvent *keyEvent(NSString *key) {
    NSArray *parts=[key componentsSeparatedByString:@"+"];
    NSString *name=[parts lastObject];
    NSDictionary *map=@{@"ArrowLeft":@[@(NSLeftArrowFunctionKey),@123],
                        @"ArrowRight":@[@(NSRightArrowFunctionKey),@124],
                        @"ArrowUp":@[@(NSUpArrowFunctionKey),@126],
                        @"ArrowDown":@[@(NSDownArrowFunctionKey),@125],
                        @"Home":@[@(NSHomeFunctionKey),@115],
                        @"End":@[@(NSEndFunctionKey),@119],
                        @"Delete":@[@(NSDeleteFunctionKey),@117],
                        @"Backspace":@[@(NSDeleteCharacter),@51],
                        @"Escape":@[@27,@53],
                        @"PageUp":@[@(NSPageUpFunctionKey),@116],
                        @"PageDown":@[@(NSPageDownFunctionKey),@121]};
    NSDictionary *letters=@{@"a":@0,@"b":@11,@"d":@2,@"e":@14,@"f":@3,@"h":@4,@"k":@40,@"n":@45,@"p":@35,@"t":@17,@"v":@9,@"y":@16,@"z":@6};
    NSArray *entry=map[name];
    unichar code=entry?[entry[0] intValue]:[name characterAtIndex:0];
    NSUInteger mods=(code>=0xf700?NSEventModifierFlagFunction:0)|
      ([name hasPrefix:@"Arrow"]?NSEventModifierFlagNumericPad:0)|
      ([parts containsObject:@"Alt"]?NSEventModifierFlagOption:0)|
      ([parts containsObject:@"Ctrl"]?NSEventModifierFlagControl:0)|
      ([parts containsObject:@"Meta"]?NSEventModifierFlagCommand:0)|
      ([parts containsObject:@"Shift"]?NSEventModifierFlagShift:0);
    NSString *plain=[NSString stringWithCharacters:&code length:1];
    if (mods&NSEventModifierFlagShift)plain=plain.uppercaseString;
    NSString *chars=plain;
    if ((mods&NSEventModifierFlagControl) && !entry) {
        unichar x=code&0x1f; chars=[NSString stringWithCharacters:&x length:1];
    }
    return [NSEvent keyEventWithType:NSEventTypeKeyDown location:NSZeroPoint modifierFlags:mods
      timestamp:NSProcessInfo.processInfo.systemUptime windowNumber:0 context:nil characters:chars
      charactersIgnoringModifiers:plain isARepeat:NO keyCode:entry?[entry[1] intValue]:[letters[name] intValue]];
}
int main(int argc, char**argv) {
  @autoreleasepool {
    [NSApplication sharedApplication];
    NSData *data=[NSData dataWithContentsOfFile:[NSString stringWithUTF8String:argv[1]]];
    NSArray *cases=[NSJSONSerialization JSONObjectWithData:data options:0 error:nil];
    NSMutableArray *results=[NSMutableArray array];
    Field *v=[[Field alloc] initWithFrame:NSMakeRect(0,0,800,360)];
    v.font=[NSFont monospacedSystemFontOfSize:15 weight:NSFontWeightRegular];
    v.richText=NO;
    for(NSArray *c in cases) @autoreleasepool {
      NSString *src=c[0]; NSUInteger focus=[src rangeOfString:@"¦"].location; NSUInteger anchor=[src rangeOfString:@"§"].location;
      NSString *text=[[src stringByReplacingOccurrencesOfString:@"¦" withString:@""] stringByReplacingOccurrencesOfString:@"§" withString:@""];
      if(anchor==NSNotFound)anchor=focus;else if(anchor<focus)focus--;else anchor--;
      v.string=text;
      [v setSelectedRange:NSMakeRange(anchor,0)];
      for (int i=0;i<abs((int)anchor-(int)focus);i++) if(anchor>focus)[v moveLeftAndModifySelection:nil];else [v moveRightAndModifySelection:nil];
      v.trace=[NSMutableArray array];
      // AppKit shares the kill buffer between cases.
      BOOL cut=NO;
      for (NSString *key in [c subarrayWithRange:NSMakeRange(1,c.count-1)]) {
        if ([key hasPrefix:@"Type:"]||[key hasPrefix:@"Paste:"]) {
           [v insertText:[key substringFromIndex:([key rangeOfString:@":"].location+1)] replacementRange:v.selectedRange];continue;
        }
        if ([key isEqualToString:@"Ctrl+y"] && !cut) {
          fprintf(stderr, "Yank needs a cut in the same case\n");
          return 1;
        }
        NSUInteger length=v.string.length;
        NSEvent *e=keyEvent(key);
        if(argc>2) [v keyDown:e]; else [v interpretKeyEvents:@[e]];
        if ([key isEqualToString:@"Ctrl+k"] && v.string.length<length) cut=YES;
      }
      NSRange sel=v.selectedRange;
      NSString *value=v.string.copy;
      NSArray *trace=v.trace.copy;
      BOOL backward=NO;
      if(sel.length>0){
        [v moveRightAndModifySelection:nil];
        backward=(v.selectedRange.length < sel.length);
      }
      NSMutableString *marked=value.mutableCopy;
      if (sel.length) [marked insertString:backward?@"§":@"¦" atIndex:NSMaxRange(sel)];
      [marked insertString:!sel.length||backward?@"¦":@"§" atIndex:sel.location];
      [results addObject:@[c,marked,trace]];
    }
    NSData *output=[NSJSONSerialization dataWithJSONObject:results options:0 error:nil];
    fwrite(output.bytes,1,output.length,stdout);puts("");
  }
}
