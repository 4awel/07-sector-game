package arena;

import java.awt.*;
import java.awt.image.*;
import java.util.*;
import static java.lang.Math.*;

/** CPU renderer. World coordinates are east, south, height, in map tiles. */
public final class Renderer {
    static final int W=960,H=540, F=515, N=256;
    final BufferedImage image=new BufferedImage(W,H,BufferedImage.TYPE_INT_RGB);
    final int[] pixels=((DataBufferInt)image.getRaster().getDataBuffer()).getData();
    final float[] depth=new float[W*H];
    final int[][] tex=new int[7][];
    double x,y,z,cs,sn,cp,sp;
    boolean overlay;
    public Renderer(){
        for(int i=0;i<tex.length;i++) tex[i]=material(i);
    }
    static int mix(int a,int b,int t){
        int u=256-t;
        return ((((a&0xff00ff)*u+(b&0xff00ff)*t)>>>8)&0xff00ff)
             | ((((a&0xff00)*u+(b&0xff00)*t)>>>8)&0xff00);
    }
    static void rect(Graphics2D g,int col,int x,int y,int w,int h){
        g.setColor(new Color(col));g.fillRect(x,y,w,h);
    }
    static int[] material(int id){
        BufferedImage im=new BufferedImage(N,N,BufferedImage.TYPE_INT_RGB);
        Graphics2D g=im.createGraphics();
        g.setRenderingHint(RenderingHints.KEY_ANTIALIASING,RenderingHints.VALUE_ANTIALIAS_ON);
        int base=new int[]{0x515565,0x296477,0xbc5130,0x747486,0x233141,0xeee0bf,0x343243}[id];
        rect(g,base,0,0,N,N);
        if(id==0 || id==6){
            rect(g,0x292c3b,0,0,256,3);rect(g,0x292c3b,0,0,3,256);
            rect(g,0x737685,4,4,252,1);
            for(int i:new int[]{10,246}) for(int j:new int[]{10,246})
                rect(g,0x333645,i,j,4,4);
            if(id==6) for(int i=0;i<256;i+=16) rect(g,0x141d2a,36,i,184,8);
        } else {
            for(int i=0;i<256;i+=16){
                rect(g,mix(base,0,67),i,0,5,N);
                rect(g,mix(base,0xffeee0,47),i+5,0,2,N);
            }
            for(int i:new int[]{0,244}){
                rect(g,0x202c3b,i,0,12,N);rect(g,0x202c3b,0,i,N,12);
                rect(g,0x778292,i+2,0,1,N);rect(g,0x778292,0,i+2,N,1);
                for(int j=25;j<240;j+=40) rect(g,0xb6b8bf,i+4,j,3,3);
            }
            rect(g,0x202532,17,18,70,21);
            for(int j=0;j<5;j++) rect(g,0xffbe51,21+j*13,22,7,13);
            if(id<=3){
                g.setFont(new Font("SansSerif",Font.BOLD,106));
                g.setColor(new Color(0xf8e7c9));g.drawString(id==1?"07":id==2?"A":"B",49,164);
                rect(g,0xf8e7c9,53,175,145,3);
            }
            rect(g,0x1b2532,153,209,82,24);
            for(int j=0;j<20;j++)rect(g,0xc0c5bf,157+j*3,213,1+j%2,15);
            rect(g,0x54f6ec,222,215,8,10);
        }
        g.dispose();
        int[] data=((DataBufferInt)im.getRaster().getDataBuffer()).getData();
        Random rng=new Random(104);
        for(int i=0;i<data.length;i++){
            int v=i/256, a=rng.nextInt(id==0?25:16);
            data[i]=mix(data[i],0,a+(id>0&&id<6?max(0,v-184):0));
        }
        return data;
    }
    // Clip a convex quad in camera space before projecting it.
    final double[][] points=new double[4][5], clipped=new double[6][5];
    void vertex(int i,double a,double b,double h,double u,double v){
        double[] p=points[i];
        double d=(a-x)*cs+(b-y)*sn;
        p[0]=(b-y)*cs-(a-x)*sn; p[1]=(h-z)*cp-d*sp;
        p[2]=d*cp+(h-z)*sp;p[3]=u;p[4]=v;
    }
    void face(int color,int mat,int shade){
        int n=0;
        for(int i=0;i<4;i++){
            double[] p=points[(i+3)%4],q=points[i];
            if((p[2]>.035)!=(q[2]>.035)){
                double t=(.035-p[2])/(q[2]-p[2]);
                double[] out=clipped[n++];
                for(int j=0;j<5;j++)out[j]=p[j]+(q[j]-p[j])*t;
            }
            if(q[2]>.035)System.arraycopy(q,0,clipped[n++],0,5);
        }
        if(n<3)return;
        double top=H,bottom=0,minX=W,maxX=0;
        for(int i=0;i<n;i++){
            double[] p=clipped[i];
            p[2]=1/p[2];p[0]=W*.5+F*p[0]*p[2];p[1]=H*.5-F*p[1]*p[2];
            p[3]*=p[2]*N;p[4]*=p[2]*N;
            top=min(top,p[1]);bottom=max(bottom,p[1]);minX=min(minX,p[0]);maxX=max(maxX,p[0]);
        }
        if(maxX<0||minX>=W)return;
        int solid=mix(color,0x17142c,shade);
        for(int j=max(0,(int)ceil(top-.5));j<min(H,ceil(bottom-.5));j++){
            double l=1e8,r=-1e8,ld=0,rd=0,lu=0,ru=0,lv=0,rv=0;
            for(int k=0;k<n;k++){
                double[] a=clipped[k],b=clipped[(k+1)%n];
                if((a[1]>j+.5)==(b[1]>j+.5))continue;
                double t=(j+.5-a[1])/(b[1]-a[1]),s=a[0]+(b[0]-a[0])*t;
                double d=a[2]+(b[2]-a[2])*t,u=a[3]+(b[3]-a[3])*t,v=a[4]+(b[4]-a[4])*t;
                if(s<l){l=s;ld=d;lu=u;lv=v;}
                if(s>r){r=s;rd=d;ru=u;rv=v;}
            }
            int start=max(0,(int)ceil(l-.5)),end=min(W,(int)ceil(r-.5));
            if(start>=end)continue;
            double dd=(rd-ld)/(r-l),du=(ru-lu)/(r-l),dv=(rv-lv)/(r-l),t=start+.5-l;
            double d=ld+dd*t,u=lu+du*t,v=lv+dv*t;
            for(int i=start+j*W;i<end+j*W;i++,d+=dd,u+=du,v+=dv){
                if(d<=depth[i])continue;
                depth[i]=(float)d;
                double dist=1/d;
                int c=mat<0?solid:mix(tex[mat][(((int)(v*dist)&255)<<8)|((int)(u*dist)&255)],0x18152c,shade);
                pixels[i]=overlay?c:mix(c,0xecaca0,min(192,(int)(dist*8)));
            }
        }
    }
    void top(double a,double b,double h,double w,double length,int c,int m,int shade){
        vertex(0,a,b,h,0,0);vertex(1,a+w,b,h,w,0);
        vertex(2,a+w,b+length,h,w,length);vertex(3,a,b+length,h,0,length);
        face(c,m,shade);
    }
    void side(double a,double b,double dx,double dy,double h,double height,int c,int m,int shade){
        vertex(0,a,b,h+height,0,0); vertex(1,a+dx,b+dy,h+height,1,0);
        vertex(2,a+dx,b+dy,h,1,1); vertex(3,a,b,h,0,1);face(c,m,shade);
    }
    void box(double a,double b,double h,double w,double length,double height,int c,int m){
        if(a>x)side(a,b,0,length,h,height,c,m,0);
        if(a+w<x)side(a+w,b+length,0,-length,h,height,c,m,55);
        if(b>y)side(a+w,b,-w,0,h,height,c,m,82);
        if(b+length<y)side(a,b+length,w,0,h,height,c,m,28);
        if(h+height<z)top(a,b,h+height,w,length,mix(c,0xffecc8,48),-1,0);
        if(h>z)top(a,b,h,w,length,c,-1,105);
    }
    void block(double a,double b,double h,double w,double length,double height,int c){
        box(a,b,h,w,length,height,c,-1);
    }
    void yard(String[] map,double yaw,double pitch){
        int horizon=(int)(H*.5+F*tan(pitch));
        int sun=(int)(W*.5+F*tan(.37-yaw));
        for(int j=0;j<H;j++){
            int t=max(0,min(256,256+(j-horizon)*256/340));
            int color=t<140?mix(0x28275b,0xcd7197,t*256/140):mix(0xcd7197,0xffcb83,(t-140)*256/116);
            Arrays.fill(pixels,j*W,(j+1)*W,color);
        }
        if(cos(.37-yaw)>0) glow(sun,horizon-189,171,0xffbb60,55);
        // Distant towers sit outside the playable enclosure.
        Random rand=new Random(823);
        for(int i=0;i<80;i++){
            double a=11+23*cos(i*PI/40),b=7+23*sin(i*PI/40),h=2+rand.nextDouble()*6;
            if((a-x)*cs+(b-y)*sn< -3)continue;
            block(a,b,0,1.8,1.6,h,0x353351);
            block(a+.1,b+.1,h,.6,.6,.45,0x26263f);
            if(i%3==0)block(a+.4,b+.4,h,.04,.04,1.4,0x30293e);
            for(double k=h-.3;k>2;k-=.5)block(a-.01,b-.01,k,1.82,1.62,.075,i%2==0?0xffba70:0x504066);
        }
        for(int j=0;j<map.length;j++)for(int i=0;i<map[j].length();i++){
            if((i-x)*cs+(j-y)*sn< -1.6)continue;
            double a=i-.5,b=j-.5;
            if(map[j].charAt(i)=='#'){
                boolean edge=i==0||j==0||i==map[j].length()-1||j==map.length-1;
                int seed=(i*17+j*31)%11;
                int m=edge?(seed%4==0?3:4):(seed%3==0?2:seed%3==1?1:4);
                double h=edge?1.58:1.26;
                box(a,b,0,1,1,h,0x354956,m);
                block(a-.005,b-.005,h,1.01,1.01,.035,0x151c29);
                if(seed%3==0)block(a-.006,b-.006,h+.036,1.012,1.012,.025,m==2?0xffb450:0x73faff);
                if(edge&&seed%3==0){
                    block(i,j,h,.035,.035,1.16,0x26273b);
                    block(i-.065,j-.065,h+1.16,.16,.16,.09,0xffcd6c);
                }
            }else{
                boolean shadow=map[j-1].charAt(i)=='#'||map[j].charAt(i-1)=='#';
                top(a,b,0,1,1,0,i==10&&j%3==1?6:0,shadow?92:0);
                if(j==7||j==3||j==11){
                    for(double off:new double[]{.09,.89})
                        top(a+.04,b+off,.002,.92,.022,0xf5b452,-1,shadow?92:0);
                    if(i%3==2)for(int k=0;k<5;k++)top(a+.12+.055*k,b+.15,.003,.025,.095,0xf3ddad,-1,24);
                }
                if(map[j-1].charAt(i)=='#')top(a,b,.004,1,.08,0x1e2030,-1,0);
                if(map[j+1].charAt(i)=='#')top(a,b+.92,.004,1,.08,0x1e2030,-1,0);
                if(map[j].charAt(i-1)=='#')top(a,b,.004,.08,1,0x1e2030,-1,0);
                if(map[j].charAt(i+1)=='#')top(a+.92,b,.004,.08,1,0x1e2030,-1,0);
            }
        }
    }
    void glow(int a,int b,int radius,int col,int core){
        for(int j=max(0,b-radius);j<min(H,b+radius);j++)for(int i=max(0,a-radius);i<min(W,a+radius);i++){
            int d=(int)sqrt((i-a)*(i-a)+(j-b)*(j-b));
            if(d>=radius)continue;
            int k=j*W+i;
            if(d<core) pixels[k]=0xfff5c2;
            else pixels[k]=mix(pixels[k],col,(radius-d)*(radius-d)*220/(radius*radius));
        }
    }
    void drone(double a,double b,int accent,double gait,boolean firing){
        int dark=0x171420,plate=0x414358;
        top(a-.31,b-.29,.007,.62,.58,0x242335,-1,0);
        for(int s:new int[]{-1,1}){
            double k=s*gait;
            block(a-.083+k,b+s*.105-.069,.04,.166,.138,.37,dark);
            block(a-.11+k,b+s*.105-.078,.14,.22,.156,.13,plate);
            block(a-.12+k,b+s*.105-.08,.015,.24,.16,.09,dark);
            block(a-.11,b+s*.23-.075,.47,.22,.15,.23,plate);
            block(a-.118,b+s*.23-.08,.64,.236,.16,.07,accent);
        }
        block(a-.155,b-.19,.34,.31,.38,.38,dark);
        block(a-.17,b-.21,.49,.34,.42,.19,plate);
        block(a-.174,b-.213,.58,.348,.426,.034,accent);
        block(a-.128,b-.142,.72,.256,.284,.245,dark);
        block(a-.14,b-.15,.86,.28,.30,.095,accent);
        block(a-.142,b-.152,.809,.284,.304,.047,0xffef9c);
        double dx=x-a,dy=y-b,dist=max(.01,hypot(dx,dy));
        for(int k=0;k<6;k++)block(a+dx/dist*k*.08-.055,b+dy/dist*k*.08-.055,.475,.11,.11,.11,dark);
        if(firing)block(a+dx/dist*.48-.07,b+dy/dist*.48-.07,.455,.14,.14,.16,0xffed85);
    }
    // Local view model, rendered in its own depth layer.
    void model(int slot,double kick,double sway,double drop,boolean flash){
        Arrays.fill(depth,0);overlay=true;
        x=0;y=sway;z=drop;cs=cos(.128);sn=sin(.128);cp=1;sp=0;
        int metal=0x273046,black=0x101524,light=0x607088,trim=slot==1?0x40f1d0:0xff903e;
        int shell=slot==1?0xe1e3d8:0xb43e26;
        double a=.565-kick,b=.255,c=-.232+kick*.32;
        // Segmented sleeve and glove
        for(int i=0;i<9;i++)block(.36+i*.077,-.103+i*.036,-.33-drop*.03+i*.012,.113,.132,.122,i==6?trim:i>6?black:i%2==0?0x2f3549:metal);
        block(a+.24,b-.086,c-.109,.18,.16,.117,black);
        block(a+.53,b-.034,c+.016,.24,.068,.071,black);
        block(a+.72,b-.039,c+.011,.1,.078,.081,metal);
        block(a+.12,b-.064,c-.05,.51,.128,.16,metal);
        for(int i=0;i<7;i++){
            block(a+.24+i*.05,b-.068,c+.017,.032,.136,.083,i==1?trim:light);
            block(a+.24+i*.05,b-.069,c+.025,.018,.138,.054,black);
        }
        block(a-.14,b-.079,c-.093,.41,.158,.19,shell);
        block(a-.15,b-.075,c-.065,.267,.15,.13,metal);
        block(a-.151,b-.065,c-.031,.025,.13,.076,black);
        block(a-.153,b-.056,c+.009,.014,.112,.009,trim);
        block(a-.154,b-.056,c-.012,.014,.068,.006,light);
        block(a-.035,b-.083,c-.09,.065,.166,.192,trim);
        block(a+.075,b-.081,c-.09,.024,.162,.188,black);
        block(a-.095,b-.048,c+.096,.66,.096,.019,black);
        for(int i=0;i<13;i++)block(a-.075+i*.049,b-.051,c+.115,.019,.102,.008,light);
        for(int i=0;i<5;i++){
            block(a+.1+i*.025,b-.082,c-.016,.014,.006,.056,black);
            block(a-.155,b-.049+i*.023,c+.031,.01,.014,.006,i==0?trim:light);
        }
        if(slot==1){
            for(int s:new int[]{-1,1})block(a+.041,b+s*.049-.008,c+.12,.102,.016,.075,black);
            block(a+.041,b-.057,c+.195,.102,.114,.014,metal);
            block(a+.039,b-.028,c+.198,.009,.056,.006,trim);
            block(a+.14,b-.003,c+.154,.006,.006,.006,trim);
        }else{
            block(a+.09,b-.057,c+.12,.236,.114,.046,black);
            block(a+.088,b-.05,c+.139,.008,.1,.016,trim);
        }
        if(flash)glow((int)(480+F*((b-y)*cs-(a+.82)*sn)/((a+.82)*cs+(b-y)*sn)),(int)(270-F*(c+.05-z)/(a+.82)),73,0xff9826,21);
    }
    public BufferedImage render(String[] map,double px,double py,double yaw,double pitch,
            double[] enemies,int slot,double kick,double sway,double drop,boolean flash){
        Arrays.fill(depth,0);overlay=false;
        x=px;y=py;z=.645;cs=cos(yaw);sn=sin(yaw);sp=sin(pitch);cp=cos(pitch);
        yard(map,yaw,pitch);
        for(int i=0;i<enemies.length;i+=5)drone(enemies[i],enemies[i+1],(int)enemies[i+2],enemies[i+3],enemies[i+4]>0);
        model(slot,kick,sway,drop,flash);
        return image;
    }
}
